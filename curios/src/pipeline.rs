//! Driving the compile pipeline for the CLI, from an admitted program to the payload a target consumes — natively the `.cwasm` both subcommands run or bundle, and for a browser the module Binaryen wrote — including the cabinet consultation that can skip the whole thing. Observing a stage is not here: that is a question about a program, and questions are `wonder`'s.
//!
//! **The payload, not the wasm module, is what this hands back**, and that is what lets one stored artifact serve `run` and `compile` alike: `run` executes it in-process exactly as it executes a fresh one, and `compile` appends it to the embedded launcher or writes it beside a page. Optimization and precompilation therefore happen here rather than in `main`, which is left dispatching.

use {
    crate::{Piece, Step, Subject, Tree, answer, apart, planned, settle, settled},
    curios::{engine, optimize, to_cwasm},
    curios_abi::ForeignStore,
    curios_common::{OsError, Qualifier, Report, STDIN_NAME, Style},
    curios_document::Documentation,
    curios_module::{Compiled, RootSource, ScopedUnit},
    curios_package::{Named, Program, Refused, Runs, Target},
    curios_pipeline::{Cache, CompileError, Fold, Judging, Progress, Stage, Took, fold_sources},
    curios_surface::Entrypoint,
    curios_verdict::Verdicts,
    curios_wasm::Module,
    curios_wonder::{Answering, Ended, Telling},
    std::{
        cell::RefCell,
        collections::BTreeSet,
        fmt, io, mem,
        path::{Path, PathBuf},
        sync::Mutex,
    },
};

/// The payload `program` is built into for `target`, taken from `cache` when nothing it was made from has changed, and compiled — and filed there — otherwise: natively the precompiled `.cwasm`, filed under the engine that will run it, and for a browser the module Binaryen wrote, which any browser runs. `cache` is the cabinet its command opened for it to file into, and `None` compiles everything and files nothing.
///
/// The scope is the program's own dependency graph and nothing else: a manifest is the only thing that says what a unit is compiled against. The error keeps the incomplete/failure split so `main` can map a goal batch to its own exit code.
///
/// `then` is what the command goes on to write in the subject's tree, which comes back with the payload for it to do so: a payload the cabinet held narrates nothing, and its tree is the subject's with no node yet.
pub fn payload_of(
    judging: &Judging,
    program: Program,
    cache: Option<Verdicts>,
    target: Target,
    then: Then,
) -> Result<Built, CompileError> {
    let subject = Subject::of(&program.named());
    let runs = match target {
        Target::Native => Runs::Native { engine: engine()? },
        Target::Browser => Runs::Browser,
    };

    let declared = program
        .home()
        .map(|home| (home.package.clone(), home.executable.clone()));
    let manifest = program.home().map(|home| home.manifest.clone());

    // Opened before the cabinet is consulted, because the entry's own text is half of what a stored payload is verified against — and it has to be the text that was *parsed*, not a re-read taken afterwards.
    let (entrypoint, loader, source) = program.opened().map_err(CompileError::Failure)?;
    let units = program.into_units();

    // A payload is filed only where all three exist: a cabinet to put it in, a declared name to file it under, and an entry its package names to verify it against. Standard input has none of them, and reaches this as the `None` that skips both the get and the put.
    let filed = cache
        .as_ref()
        .zip(declared.as_ref())
        .zip(source.name())
        .map(|((cache, name), entry)| {
            (
                cache,
                curios_verdict::Program {
                    package: &name.0,
                    executable: &name.1,
                    entry,
                    text: source.text(),
                    loader: &loader,
                    tests: None,
                },
            )
        });

    // The sources the fold compiles, handed to both halves of the payload family, which is what keeps the three agreeing about which units the compilation holds and where each is filed: the probe refuses a unit the cabinet may not file, and the write must refuse the same one.
    let sources = fold_sources(&units);

    if let Some((cache, program)) = &filed
        && let Some((payload, foreigns)) = cache.payload_get(program, &sources, runs)
    {
        return Ok(Built {
            payload,
            foreigns,
            tree: Tree::of(&subject, manifest.as_deref()),
        });
    }

    let (payload, foreigns, mut steps) = compile_entry(
        Fold::new(
            judging,
            &units,
            cache.as_ref().map(|cache| cache as &dyn Cache),
        ),
        &entrypoint,
        &loader,
        Steps::program(&subject, manifest.as_deref(), then),
        cache.as_ref(),
        |module| match target {
            Target::Native => to_cwasm(module).map_err(CompileError::from),
            Target::Browser => optimize(module).map_err(CompileError::from),
        },
    )?;

    if let Some((cache, program)) = &filed {
        steps.storing(|| cache.payload_put(program, &sources, &payload, &foreigns, runs));
    }

    Ok(Built {
        payload,
        foreigns,
        tree: steps.into_tree(),
    })
}

/// A program built: the payload its target consumes, the rows it imports, and its subject's tree, for the command to go on writing where it does more for the subject.
pub struct Built {
    pub payload: Vec<u8>,
    pub foreigns: ForeignStore,
    pub tree: Tree,
}

/// The interface of `library`'s unit — a package's library, compiled after its scope — made from the compilation that builds it, whose units are filed into `verdicts` when there is one.
///
/// **A build, where the `wonder` engine's reading of the same record is a question.** A library documented is a library compiled, and what was compiled is worth what `run` and `test` keep of theirs; the engine's `documentation` files the units a build would have and writes no pages, which is as far as a question goes. The compilation runs to completion first, the certifier included, so a library that does not check is not documented and reports what stopped it exactly as `run` would.
///
/// The library is `subject`, whose tree comes back with the record for the command to close with where it wrote the pages.
pub fn documentation_of(
    judging: &Judging,
    library: &ScopedUnit,
    verdicts: Option<&Verdicts>,
    subject: &Subject,
) -> Result<(Documentation, Tree), CompileError> {
    let mut steps = Steps::library(subject);
    let documented = Fold::new(
        judging,
        &library.scope,
        verdicts.map(|verdicts| verdicts as &dyn Cache),
    )
    .documentation(&library.unit, &mut |progress| {
        steps.told(progress, verdicts)
    });

    steps.ended(&documented);

    documented.map(|documentation| (documentation, steps.into_tree()))
}

/// Standard input, drained to end — once, by admission, since a second read finds nothing. The program's own standard input is gone once the compiler has read the source out of it, so a read of it reports the end of the input: unavoidable when both want one descriptor, and the reason a program that reads its input belongs in a file.
pub fn drained() -> Result<String, Box<Report>> {
    io::read_to_string(io::stdin()).map_err(|error| {
        Refused::of("unreadable input")
            .stating("standard input could not be read")
            .stating(OsError(&error))
            .about_named(STDIN_NAME)
    })
}

/// Compile `entrypoint` against `units` in the order given, and make the payload `finish` makes of the module, narrated by `steps` beside `verdicts`, the one the fold files into: they come back with the payload, for whoever files it to say so.
///
/// The program's last build node stays open until `finish` returns, so what it reports is what the payload took: the optimized program emitted and compiled to what a run executes.
pub fn compile_entry<P>(
    fold: Fold<'_>,
    entrypoint: &Entrypoint,
    loader: &RootSource,
    steps: Steps,
    verdicts: Option<&Verdicts>,
    finish: impl FnOnce(&Module) -> Result<P, CompileError>,
) -> Result<(P, ForeignStore, Steps), CompileError> {
    // Two callbacks write one narration, the stages a program reaches and the units the fold goes through, so it is lent to each in turn.
    let steps = RefCell::new(steps);
    let compiled = fold
        .compile(
            entrypoint,
            loader,
            &mut |stage| steps.borrow_mut().reached(&stage),
            &mut |progress| steps.borrow_mut().told(progress, verdicts),
        )
        .and_then(|(module, foreigns)| finish(&module).map(|payload| (payload, foreigns)));
    let mut steps = steps.into_inner();

    steps.ended(&compiled);

    compiled.map(|(payload, foreigns)| (payload, foreigns, steps))
}

/// What follows a program's build in its subject's tree, which is what the connector of its last node says, `emit` or the `store` after it.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Then {
    /// Nothing: the program's own output, or the end of the command.
    Nothing,
    /// More nodes of the same tree: a `write`, a `serve`, the subject's tests.
    More,
}

/// What a narration makes of its subject beyond the units it stands on.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Closing {
    /// The entry program, compiled after every unit and built: its `check`, `build` and `emit`, and what follows them.
    Program(Then),
    /// The entry program, checked and built no further: its `check`, and its `store` where there is a cabinet, are its tree's nodes.
    Checked,
    /// Nothing: only the units are narrated, where a question reprints the program or reads it rather than checks it.
    Units,
    /// The library, compiled after its scope, where no program is compiled: its tree goes on past the fold.
    Library,
}

/// How a narrated compile ended.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum How {
    /// It reached its end.
    Done,
    /// Written goals alone stopped it, this many.
    Goals(usize),
    /// It was refused, or, where what could not be done was the payload, failed.
    Stopped,
}

impl How {
    /// How a compile that came to `compiled` ended.
    fn of<T>(compiled: &Result<T, CompileError>) -> Self {
        match compiled {
            Ok(_) => How::Done,
            Err(CompileError::Incomplete(goals)) => How::Goals(goals.len()),
            Err(_) => How::Stopped,
        }
    }
}

/// Why something was not stored, as one reason is told from another: the compiler's own reason for skipping it, by its words, and the error it could not be written for by its kind, since its text names a path of its own at each unit.
#[derive(PartialEq, Eq, PartialOrd, Ord)]
enum Unstored {
    Skipped(String),
    Refused(io::ErrorKind),
}

/// The reasons the command has said something was not stored for: each is said once, beneath the first `store` node it closed.
static WHY_UNSTORED: Mutex<BTreeSet<Unstored>> = Mutex::new(BTreeSet::new());

/// Close the open `store` node of `tree` by what the cabinet `took` of each thing it was handed there: as finished only where it stored something and left nothing out, as refused where any of it could not be written, and as skipped where the compiler chose to store less, with why beneath the first node closed for that reason, what refused it first. A cabinet nobody can write refuses everything alike, so the reason is one line however much went past it.
fn stored(tree: &mut Tree, took: impl IntoIterator<Item = io::Result<Took>>) {
    let (mut stored, mut skipped, mut refused) = (false, false, false);
    let (mut refusals, mut skips) = (Vec::new(), Vec::new());
    let mut said = WHY_UNSTORED
        .lock()
        .expect("nothing panics while it is held");
    for took in took {
        match took {
            Ok(Took::Stored) => stored = true,
            // What has no place in the cabinet leaves the node to what does.
            Ok(Took::Nowhere) => {}
            Ok(Took::Skipped(reason)) => {
                skipped = true;
                if said.insert(Unstored::Skipped(reason.clone())) {
                    skips.push(Piece::from(reason));
                }
            }
            Err(error) => {
                refused = true;
                if said.insert(Unstored::Refused(error.kind())) {
                    refusals.push(Piece::from(error.to_string()));
                }
            }
        }
    }
    drop(said);

    if refused {
        refusals.append(&mut skips);
        tree.ending_beneath("refused", refusals);
    } else if stored && !skipped {
        tree.done();
    } else {
        tree.outcome_beneath("skipped", skips);
    }
}

/// A compile narrated: a tree for each unit the fold compiles, with a `check` node and, where there is a cabinet, a `store` node; and the subject's own tree, whose `check`, `build` and `emit` nodes open and close as the program reaches each stage, and whose `store` node follows them, or its `check` where it is built no further. What the cabinet held narrates nothing.
///
/// The nodes outlive each event, which is why they are kept here rather than written whole: `check` and the `; 1.4s` that closes it are two writes to one line, with the work between them.
pub struct Steps {
    subject: Subject,
    manifest: Option<PathBuf>,
    closing: Closing,
    /// The unit the fold last compiled, by the prefix it claims, and its tree, kept past its last node since a library's is the subject's.
    unit: Option<(Qualifier, Tree)>,
    program: Option<Tree>,
    /// Whether the program's open node is `emit`, the one a failure ends rather than a refusal.
    emitting: bool,
    /// Whether the program is compiled beside a cabinet, so that a `store` node follows its build.
    stores: bool,
    /// What the cabinet took of the declarations of a program being built, which its check files and its `store` node says.
    declarations: Option<io::Result<Took>>,
    /// Whether the program is the one that runs the subject's tests, which its tree says beside the subject as the unit's tree compiled with them does.
    tests: bool,
}

impl Steps {
    fn new(subject: &Subject, manifest: Option<&Path>, closing: Closing) -> Self {
        Self {
            subject: subject.clone(),
            manifest: manifest.map(Path::to_path_buf),
            closing,
            unit: None,
            program: None,
            emitting: false,
            stores: false,
            declarations: None,
            tests: false,
        }
    }

    /// The narration of a program's compile: `subject` is the entry, named beside `manifest` where the invocation stands elsewhere, and `then` what follows its build.
    pub fn program(subject: &Subject, manifest: Option<&Path>, then: Then) -> Self {
        Self::new(subject, manifest, Closing::Program(then))
    }

    /// The narration of the program that runs `subject`'s tests: a program's, its tree saying beside the subject that it is the tests'.
    pub fn tests(subject: &Subject, manifest: Option<&Path>, then: Then) -> Self {
        Self {
            tests: true,
            ..Self::program(subject, manifest, then)
        }
    }

    /// The narration of a library's compile, where no program is: `subject` is the library, compiled after its scope, and its tree goes on past the fold.
    pub fn library(subject: &Subject) -> Self {
        Self::new(subject, None, Closing::Library)
    }

    /// Whether `unit`'s tree goes on past the fold: the library's own does, for what its command writes of it.
    fn goes_on(&self, unit: &Qualifier) -> bool {
        self.closing == Closing::Library && self.subject_of(unit) == self.subject
    }

    /// What the tree of `unit` is headed by: the subject itself at the compilation root, which nothing but the subject claims, and the unit by its prefix below it.
    fn subject_of(&self, unit: &Qualifier) -> Subject {
        match unit.is_root() {
            true => self.subject.clone(),
            false => Subject::Mounted(*unit),
        }
    }

    /// The tree of `unit`, where it is the unit the fold took on: an event names the unit it is of, so it is drawn on that unit's tree and on no other.
    fn tree_of(&mut self, unit: &Qualifier) -> Option<&mut Tree> {
        self.unit
            .as_mut()
            .filter(|(held, _)| held == unit)
            .map(|(_, tree)| tree)
    }

    /// The tree of a program checked and built no further, whose declarations are what it files: filed once its check has ended, at a node of their own, where a program being built files them within its check and says what came of it at the node of all it files ([`Steps::storing`]).
    fn checked(&mut self) -> Option<&mut Tree> {
        match self.closing {
            Closing::Checked => self.program.as_mut(),
            Closing::Program(_) | Closing::Units | Closing::Library => None,
        }
    }

    /// Fold one [`Progress`] event onto the trees, opening and closing nodes as units and the entry begin and end. `verdicts` is the one the fold files into, which says whether a unit or the program has a `store` node to come.
    pub fn told(&mut self, progress: Progress<'_>, verdicts: Option<&Verdicts>) {
        match progress {
            Progress::Planned { units } => planned(units),
            // A recompile over a baseline reads as a compile: what the node reports is that the unit is being checked and how long it took.
            Progress::Compiling {
                unit: prefix,
                compiled,
            }
            | Progress::Recompiling {
                unit: prefix,
                compiled,
            } => {
                let subject = self.subject_of(prefix);
                // A question compiles its subject with its tests and then again as what stands on it is built: the first tree says so beside its subject, which tells the two trees of one unit apart.
                let mut tree = match compiled {
                    Compiled::Tested => Tree::tested(&subject, None),
                    Compiled::Built => Tree::of(&subject, None),
                };
                let check = Step::Check;

                tree.open(check, verdicts.is_none() && !self.goes_on(prefix));
                self.unit = Some((*prefix, tree));
            }
            // The entry program is the subject, and its compile a tree of its own after every unit's. A build checks it whether or not the cabinet held its declarations, since it is erased and linked either way; a question that only checks it has nothing to narrate of one the cabinet held.
            Progress::Entry { held } => {
                self.stores = verdicts.is_some();
                let last = match (self.closing, held) {
                    (Closing::Program(_), _) => false,
                    (Closing::Checked, false) => !self.stores,
                    (Closing::Checked, true) | (Closing::Units | Closing::Library, _) => return,
                };
                let mut tree = program_tree(&self.subject, self.manifest.as_deref(), self.tests);

                tree.open(Step::Check, last);
                self.program = Some(tree);
            }
            // What the cabinet held is not narrated, and is settled.
            Progress::Reused(_) => settled(),
            // How far a check has come is the open check's own: that of the unit in hand, or the program's, whose declarations the empty prefix tells of.
            Progress::Walked { unit, done, of, on } => {
                let tree = match &mut self.unit {
                    Some((held, tree)) if *held == *unit => Some(tree),
                    _ if unit.is_root() => self.program.as_mut(),
                    _ => None,
                };
                if let Some(tree) = tree
                    && tree.is_open()
                {
                    tree.walked(done, of, on.map(|name| name.faithful().to_string()));
                }
            }
            // A unit's check ends with the fold's step, which settles it; the entry's has ended already, where its lowering began.
            Progress::Compiled { unit } => {
                if let Some(tree) = self.tree_of(unit)
                    && tree.is_open()
                {
                    tree.done();
                    settled();
                }
            }
            Progress::Filing { unit } => {
                let last = !self.goes_on(unit);

                if let Some(tree) = self.tree_of(unit) {
                    tree.open(Step::Store, last);
                } else if let Some(tree) = self.checked() {
                    tree.done();
                    tree.open(Step::Store, true);
                }
            }
            Progress::Filed { unit, took } => {
                if let Some(tree) = self.tree_of(unit) {
                    stored(tree, [took]);
                } else if let Some(tree) = self.checked() {
                    stored(tree, [took]);
                } else if let Closing::Program(_) = self.closing {
                    self.declarations = Some(took);
                }
            }
        }
    }

    /// Fold a stage the entry program reached onto its tree: its erased form ends `check` and begins `build`, and its optimized form ends `build` and begins `emit`, which lasts until the payload is made, the last node where nothing is stored after it. A program that is only checked has neither.
    pub fn reached(&mut self, stage: &Stage<'_>) {
        let (Closing::Program(then), Some(tree)) = (self.closing, &mut self.program) else {
            return;
        };

        match stage {
            Stage::Anf(_) => {
                tree.done();
                tree.open(Step::Build, false);
            }
            Stage::CpsOptm(_) => {
                tree.done();
                tree.open(Step::Emit, then == Then::Nothing && !self.stores);
                self.emitting = true;
            }
            _ => {}
        }
    }

    /// File what the program was built into by `file`, at the `store` node that follows its build, which closes on what the cabinet took of that and of the declarations its check filed. One node for both, since either costs the next compile and says the one thing of the cabinet.
    pub fn storing(&mut self, file: impl FnOnce() -> io::Result<Took>) {
        // A test program that schedules no test is built into nothing, and its tree goes on to the tally that closes it.
        let last = self.closing == Closing::Program(Then::Nothing) && self.emitting;
        let tree = self
            .program
            .as_mut()
            .expect("a program that was built was announced");

        tree.open(Step::Store, last);
        let took = file();
        stored(tree, self.declarations.take().into_iter().chain([took]));
    }

    /// Close the node the compile ended in, where one is open, and answer whether one was: with what it took where the compile reached its end, with the count of the goals where they alone stopped it, as `failed` where the payload could not be made, and as `refused` in every other case.
    pub fn closed(&mut self, how: How) -> bool {
        let emitting = self.emitting;
        let open = self
            .unit
            .as_mut()
            .map(|(_, tree)| tree)
            .into_iter()
            .chain(self.program.as_mut())
            .find(|tree| tree.is_open());
        let Some(tree) = open else {
            return false;
        };

        match how {
            How::Done => tree.done(),
            How::Goals(1) => tree.ending("1 goal"),
            How::Goals(goals) => tree.ending(&format!("{goals} goals")),
            How::Stopped if emitting => tree.ending("failed"),
            How::Stopped => tree.ending("refused"),
        }

        true
    }

    /// [`Steps::closed`] by what a build's compile came to, a blank line then parting the tree from the reports of what stopped it.
    pub fn ended<T>(&mut self, compiled: &Result<T, CompileError>) {
        if self.closed(How::of(compiled)) && compiled.is_err() {
            apart();
        }
    }

    /// The subject's tree, for the command to go on writing: the one the compile opened, or the subject's with no node yet where nothing of it had to be compiled.
    pub fn into_tree(self) -> Tree {
        let opened = match self.closing {
            Closing::Program(_) | Closing::Checked => self.program,
            Closing::Units => None,
            Closing::Library => self
                .unit
                .filter(|(unit, _)| Subject::Mounted(*unit) == self.subject)
                .map(|(_, tree)| tree),
        };

        opened.unwrap_or_else(|| program_tree(&self.subject, self.manifest.as_deref(), self.tests))
    }
}

/// The tree of `subject`'s program, beside `manifest` as [`Tree::of`] names it, and `· tests` beside it where the program runs the subject's tests, whether its build was narrated or its payload reused.
pub fn program_tree(subject: &Subject, manifest: Option<&Path>, tests: bool) -> Tree {
    match tests {
        true => Tree::tested(subject, manifest),
        false => Tree::of(subject, manifest),
    }
}

/// A question narrated, as [`Telling`] tells it: each subject's compile as a build's is, the units it had to compile and, where the question checks a program, the program's own `check` and `store`; and a blank line ahead of the answer where anything was narrated.
pub struct Asking {
    /// Whether the question checks a program, and so narrates its check. A rung or a cost reprints the program, and a question about its names reads it: those narrate what it stands on and never the program.
    checks: bool,
    /// The narration of the subject in hand.
    steps: Option<Steps>,
    /// Whether anything was narrated that no blank line has yet parted from what follows.
    narrated: bool,
    /// Whoever reads the answer, on standard output.
    answered: Style,
}

impl Asking {
    /// The narration of a question that checks what it is asked about, its answer written for `answered`.
    pub fn checking(answered: Style) -> Self {
        Self {
            checks: true,
            steps: None,
            narrated: false,
            answered,
        }
    }

    /// The narration of a question that reprints or reads the program it is asked about, and so narrates only the units the program stands on.
    pub fn reading(answered: Style) -> Self {
        Self {
            checks: false,
            ..Self::checking(answered)
        }
    }

    /// Part what was narrated from what follows it, once, the live status cleared before the answer is written past it.
    fn parted(&mut self) {
        if mem::take(&mut self.narrated) {
            apart();
        }
        settle();
    }
}

impl Telling for Asking {
    fn asked(&mut self, named: &Named, manifest: Option<&Path>) {
        let closing = match (self.checks, named) {
            // A library is a unit, narrated as each unit of its scope is.
            (_, Named::Library(_)) | (false, _) => Closing::Units,
            (true, _) => Closing::Checked,
        };

        self.steps = Some(Steps::new(&Subject::of(named), manifest, closing));
    }

    fn step(&mut self, progress: Progress<'_>, verdicts: Option<&Verdicts>) {
        let Some(steps) = &mut self.steps else {
            return;
        };

        match progress {
            Progress::Compiling { .. } | Progress::Recompiling { .. } => self.narrated = true,
            // A program that is not narrated begins once every unit it stands on is compiled, and what a question prints of it follows from there.
            Progress::Entry { .. } if steps.closing == Closing::Units => {
                if mem::take(&mut self.narrated) {
                    apart();
                }
                settle();
            }
            Progress::Entry { held: false } => self.narrated = true,
            _ => {}
        }
        steps.told(progress, verdicts);
    }

    fn ended(&mut self, ended: Ended) {
        if let Some(mut steps) = self.steps.take() {
            steps.closed(match ended {
                Ended::Done => How::Done,
                Ended::Goals(goals) => How::Goals(goals),
                Ended::Refused => How::Stopped,
            });
        }
    }
}

impl Answering for Asking {
    fn answering(&mut self) -> fn(fmt::Arguments<'_>) {
        self.parted();

        answer
    }

    fn reader(&self) -> Style {
        self.answered.clone()
    }
}
