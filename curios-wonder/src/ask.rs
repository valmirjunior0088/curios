//! The one-shot transport: ask about what the command line admitted, and render the answer for a reader.
//!
//! **The answer goes to stdout, and nothing else does** ([`answer`]). A query executes no program, so stdout is free to be the answer — which is what lets `curios wonder --stage wasm app > app.wat` mean what it says. Status lines stay on stderr as everywhere else, told to whoever narrates the question ([`Telling`]): that the cabinet took nothing of what it compiled, handed to the caller, which has the terminal to say it on.
//!
//! **Exit 0 means the question was answered.** A question that could not be asked is exit 1: no such subject, no such stage, a scope that cannot be assembled. One that a program stops before its answer exits as a build does, 2 when written goals alone stopped it and 1 when anything was refused: what stopped it goes to stderr, and stdout stays empty rather than holding text nothing downstream expected. How far a program must come is each question's: `--classes` needs its lowering alone, and `--false` answers a refusal of the checkers, which is what it asks for.

use {
    crate::{
        Answer, Classed, Declaration, DeclaredTest, Described, Diagnosed, Diagnosis, Exported,
        Fact, Fate, Origin, PartRefusal, Referent, Refusal, Rendering, Row, Severity, Stands,
        Subject, Unanswered, Unfooted, UnitPartRefusal, UnitRendering, Unput, checked, classed,
        core_text_unit_stage, declared_tests, described, diagnostics, errors, exposing, falsified,
        footprint, named_part, named_unit_stage, placed, referent, stage, unit_stage,
    },
    curios_common::{
        About, Kind, MAX_LINE_WIDTH, OsError, Qualifier, Report, STDIN_NAME, Said, Source, Style,
    },
    curios_core::{Global, Unresolved},
    curios_module::{Brought, LoadError, Overlay, ScopedUnit},
    curios_package::{Entry, Home, Library, LooseModule, Program, Refused, Selection},
    curios_pipeline::{CompileError, Judging, PartRung, Progress, Put, Rung, UnitRung},
    curios_surface::WrittenIn,
    curios_verdict::{Session, Verdicts},
    std::{
        fmt::Display,
        fs,
        io::{self, Write},
        mem,
        path::{Path, PathBuf},
        process,
        str::FromStr,
        sync::Arc,
    },
};

/// The code a command ends with where the reader of its answer has gone, which is the one a program whose reader has gone ends with (`/std`'s `print`): what a shell reports of a process a broken pipe ended.
const READER_GONE: i32 = 141;

/// Write `text`, part of an answer, on standard output, or end the command where it takes no more ([`unwritable_output`]).
pub fn answer(text: impl Display) {
    if let Err(error) = write!(io::stdout(), "{text}") {
        unwritable_output(&error);
    }
}

/// End the command where standard output takes no more of what the command writes there, `error` being why.
///
/// **A reader that has gone ends the command, with nothing said.** An answer is written for whoever reads it, and `curios wonder --stage wasm | head` is a reader that leaves early: once it has, no line more has anyone to read it, a sentence about the pipe least of all, so the command ends there as a filter does. Any other failure to write is said, and fails the command.
pub fn unwritable_output(error: &io::Error) -> ! {
    if error.kind() == io::ErrorKind::BrokenPipe {
        process::exit(READER_GONE);
    }
    eprintln!(
        "{}",
        Refused::of("unwritable output")
            .stating("standard output could not be written")
            .stating(OsError(error))
            .about_named("<stdout>")
            .render()
    );
    process::exit(1)
}

/// Whoever a question tells of its work as it goes, beside the answer it writes on standard output: each subject as it is taken on, each step of the subject's compile, how that compile ended, that an answer is about to be written, and why the cabinet took nothing where it could not. The command line narrates with it; the language server asks in silence (`Silent`).
pub trait Telling {
    /// A subject is about to be compiled: what a report names it, and the manifest that declares it where one does.
    fn asked(&mut self, named: &curios_package::Named, manifest: Option<&Path>);

    /// A step of the compile in hand, beside the cabinet it files into, which says for itself whether it took what it was handed.
    fn step(&mut self, progress: Progress<'_>, verdicts: Option<&Verdicts>);

    /// The compile in hand is over.
    fn ended(&mut self, ended: Ended);

    /// An answer is about to be written on standard output.
    fn answering(&mut self);

    /// Whoever reads the answer on standard output: where they stand and whether they see colour, which is what a diagnostic of the answer is written for.
    fn reader(&self) -> Style;
}

/// A question asked in silence.
pub struct Silent;

impl Telling for Silent {
    fn asked(&mut self, _: &curios_package::Named, _: Option<&Path>) {}

    fn step(&mut self, _: Progress<'_>, _: Option<&Verdicts>) {}

    fn ended(&mut self, _: Ended) {}

    fn answering(&mut self) {}

    fn reader(&self) -> Style {
        Style::plain()
    }
}

/// How the compile of a question's subject ended, read off what it reported: a lint stops nothing, so a subject that reported only lints ended as one that reported nothing did.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Ended {
    /// It reached its end.
    Done,
    /// Written goals alone stopped it, this many.
    Goals(usize),
    /// It was refused.
    Refused,
}

impl Ended {
    /// How a compile that reported `diagnostics` ended.
    pub fn of(diagnostics: &[Diagnosis]) -> Self {
        let count = |severity| {
            diagnostics
                .iter()
                .filter(|diagnostic| diagnostic.severity == severity)
                .count()
        };

        match (count(Severity::Error), count(Severity::Goal)) {
            (0, 0) => Ended::Done,
            (0, goals) => Ended::Goals(goals),
            _ => Ended::Refused,
        }
    }

    /// How a compile that came to `compiled` ended.
    fn of_compile<T>(compiled: &Result<T, CompileError>) -> Self {
        match compiled {
            Ok(_) => Ended::Done,
            Err(CompileError::Incomplete(goals)) => Ended::Goals(goals.len()),
            Err(_) => Ended::Refused,
        }
    }
}

/// What a question asked of a file's text came to: its answer, and how the check that read the file ended. The lowering answers a place whatever elaboration said after it, so an answer alone does not say whether its unit was taken.
#[derive(Debug)]
pub struct Answered<T> {
    pub answer: T,
    pub ended: Ended,
}

/// One thing a question can be about, resolved: the subject, what a report names it with the manifest that declares it, and the cabinet it reads and files into.
pub struct Asked {
    pub subject: Subject,
    /// What a report names the subject — none for the prelude's scope alone, which has nothing of its own to compile or narrate.
    pub named: Option<curios_package::Named>,
    pub manifest: Option<PathBuf>,
    pub verdicts: Option<Verdicts>,
}

impl Asked {
    /// Every subject `selection` is asked about: one for a program, a library or a loose module, and for the governing package entire its library and then every program it declares, each a subject of its own.
    pub fn every(selection: Selection) -> Result<Vec<Self>, Box<Report>> {
        Ok(match selection {
            Selection::Program(program) => vec![Self::about_program(program)?],
            Selection::Library(library) => vec![Self::about_library(library)],
            Selection::Module(module) => vec![Self::about_module(module)],
            Selection::Entire(entire) => {
                let (library, programs) = entire.parts()?;
                let mut asked = Vec::new();
                if let Some(library) = library {
                    asked.push(Self::about_library(library));
                }
                for program in programs {
                    asked.push(Self::about_program(program)?);
                }
                asked
            }
        })
    }

    /// A program, asked about as its entry: a file, or the text read where it was admitted — of Curios/Core, read by Curios/Core's own door, a `.crsc` being loose wherever it sits.
    fn about_program(program: Program) -> Result<Self, Box<Report>> {
        let origin = origin_of(program.entry(), program.read());
        let verdicts = program.home().map(|home| {
            Verdicts::at(home.cabinet.clone()).executing(&home.package, &home.executable)
        });
        let declares = program.declares();
        let package = program.home().map(Home::package_root);
        let named = program.named();
        let manifest = program.home().map(|home| home.manifest.clone());
        let subject = match origin.written() {
            WrittenIn::Program => Subject::Entry {
                units: program.into_units(),
                origin,
                declares,
                package,
            },
            WrittenIn::CoreText => Subject::CoreText { origin },
        };

        Ok(Self {
            subject,
            named: Some(named),
            manifest,
            verdicts,
        })
    }

    /// A loose module, asked about as the unit it is, its declarations at the compilation root — of Curios/Core, read by Curios/Core's own door. No manifest declares it, and no cabinet files it.
    fn about_module(module: LooseModule) -> Self {
        let origin = origin_of(module.entry(), Some(module.read()));
        let subject = match origin.written() {
            WrittenIn::Program => Subject::Unit {
                scoped: ScopedUnit {
                    scope: Vec::new(),
                    unit: module.unit(),
                },
            },
            WrittenIn::CoreText => Subject::CoreText { origin },
        };

        Self {
            subject,
            named: Some(module.named()),
            manifest: None,
            verdicts: None,
        }
    }

    /// A library, asked about as the unit entire.
    fn about_library(library: Library) -> Self {
        Self {
            named: Some(library.named()),
            manifest: Some(library.manifest),
            subject: Subject::Unit {
                scoped: library.units,
            },
            verdicts: Some(Verdicts::at(library.cabinet)),
        }
    }

    /// The prelude's scope alone ([`Subject::prelude`]), with no manifest and no cabinet.
    fn about_the_prelude() -> Self {
        Self {
            subject: Subject::prelude(),
            named: None,
            manifest: None,
            verdicts: None,
        }
    }

    /// Compile over what `session` already compiled — see [`Session`]. A question with no cabinet, about a file no package declares, files nothing and keeps what it compiles in the session all the same (`Verdicts::kept_by`): the next keystroke compiles over it.
    pub fn reusing(mut self, session: &Session) -> Self {
        match &mut self.verdicts {
            Some(verdicts) => verdicts.reuse(session.clone()),
            None => self.verdicts = Some(Verdicts::kept_by(session.clone())),
        }

        self
    }

    /// The subject and its cabinet, `telling` told that the subject is taken on.
    fn taken(self, telling: &mut dyn Telling) -> (Subject, Option<Verdicts>) {
        if let Some(named) = &self.named {
            telling.asked(named, self.manifest.as_deref());
        }

        (self.subject, self.verdicts)
    }

    /// Every diagnostic, goal and lint the subject reports, with what it reached, `telling` told of the compile as it goes.
    pub fn diagnosed(
        self,
        judging: &Judging,
        overlay: &Overlay,
        telling: &mut dyn Telling,
    ) -> Diagnosed {
        let (subject, verdicts) = self.taken(telling);
        let verdicts = verdicts.as_ref();
        let diagnosed = diagnostics(judging, subject, overlay, verdicts, &mut |progress| {
            telling.step(progress, verdicts);
        });
        telling.ended(Ended::of(&diagnosed.diagnostics));

        diagnosed
    }

    /// [`Asked::diagnosed`], with what the same check leaves of `file` ([`Diagnosed::placed`]).
    pub fn checked(
        self,
        judging: &Judging,
        overlay: &Overlay,
        file: &Path,
        telling: &mut dyn Telling,
    ) -> Diagnosed {
        let (subject, verdicts) = self.taken(telling);
        let verdicts = verdicts.as_ref();
        let diagnosed = checked(judging, subject, overlay, verdicts, file, &mut |progress| {
            telling.step(progress, verdicts);
        });
        telling.ended(Ended::of(&diagnosed.diagnostics));

        diagnosed
    }

    /// Every test the subject declares, in declaration order.
    pub fn tests(
        self,
        judging: &Judging,
        overlay: &Overlay,
        telling: &mut dyn Telling,
    ) -> Result<Vec<DeclaredTest>, CompileError> {
        let (subject, verdicts) = self.taken(telling);
        let verdicts = verdicts.as_ref();
        let declared = declared_tests(judging, subject, overlay, verdicts, &mut |progress| {
            telling.step(progress, verdicts);
        });
        telling.ended(Ended::of_compile(&declared));

        declared
    }

    /// The subject's rung `rung`, handed to `shown` where the driver emits it.
    pub fn staged(
        self,
        judging: &Judging,
        overlay: &Overlay,
        rung: Rung,
        shown: impl FnMut(&str),
        telling: &mut dyn Telling,
    ) -> Result<Rendering, Refusal> {
        let (subject, verdicts) = self.taken(telling);
        let cache = verdicts.as_ref();
        let reached = stage(
            judging,
            subject,
            overlay,
            cache,
            rung,
            shown,
            &mut |progress| telling.step(progress, cache),
        );
        telling.ended(match &reached {
            Ok(rendering) => Ended::of(&rendering.diagnostics),
            Err(Refusal::Unanswered(Unanswered::Diagnostics(diagnostics))) => {
                Ended::of(diagnostics)
            }
            _ => Ended::Done,
        });

        reached
    }

    /// What `path` names in the subject's scope, and its part at the unit's rung `rung` ([`named_unit_stage`]).
    pub fn named_unit_staged(
        self,
        judging: &Judging,
        overlay: &Overlay,
        path: &Global,
        rung: UnitRung,
        telling: &mut dyn Telling,
    ) -> Result<Option<(Described, String)>, UnitPartRefusal> {
        let (subject, verdicts) = self.taken(telling);
        let cache = verdicts.as_ref();
        let staged = named_unit_stage(
            judging,
            subject,
            path,
            rung,
            overlay,
            cache,
            &mut |progress| {
                telling.step(progress, cache);
            },
        );
        telling.ended(match &staged {
            Err(UnitPartRefusal::Unanswered(Unanswered::Diagnostics(diagnostics))) => {
                Ended::of(diagnostics)
            }
            _ => Ended::Done,
        });

        staged
    }

    /// What `path` names in the program's scope, and its part at the rung past a unit's `rung` ([`named_part`]).
    pub fn named_part(
        self,
        judging: &Judging,
        overlay: &Overlay,
        path: &Global,
        rung: PartRung,
        telling: &mut dyn Telling,
    ) -> Result<Option<(Described, String)>, PartRefusal> {
        let (subject, verdicts) = self.taken(telling);
        let cache = verdicts.as_ref();
        let staged = named_part(
            judging,
            subject,
            path,
            rung,
            overlay,
            cache,
            &mut |progress| {
                telling.step(progress, cache);
            },
        );
        telling.ended(match &staged {
            Err(PartRefusal::Diagnostics(diagnostics)) => Ended::of(diagnostics),
            _ => Ended::Done,
        });

        staged
    }

    /// What `path` names in the program's scope, and what the program holds of each function of its text ([`footprint()`]).
    pub fn footprinted(
        self,
        judging: &Judging,
        overlay: &Overlay,
        path: &Global,
        telling: &mut dyn Telling,
    ) -> Result<Option<(Described, Vec<Row>)>, Unfooted> {
        let (subject, verdicts) = self.taken(telling);
        let cache = verdicts.as_ref();
        let footprint = footprint(judging, subject, path, overlay, cache, &mut |progress| {
            telling.step(progress, cache);
        });
        telling.ended(match &footprint {
            Err(Unfooted::Diagnostics(diagnostics)) => Ended::of(diagnostics),
            _ => Ended::Done,
        });

        footprint
    }

    /// What the checkers say of the subject's closing term put at `False` ([`falsified`](falsified())), `telling` told of the compile as it goes.
    pub fn falsified(
        self,
        judging: &Judging,
        overlay: &Overlay,
        telling: &mut dyn Telling,
    ) -> Result<Put, Unput> {
        let (subject, verdicts) = self.taken(telling);
        let cache = verdicts.as_ref();
        let put = falsified(judging, subject, overlay, cache, &mut |progress| {
            telling.step(progress, cache);
        });
        telling.ended(match &put {
            Err(Unput::Diagnostics(diagnostics)) => Ended::of(diagnostics),
            _ => Ended::Done,
        });

        put
    }

    /// What stands at `place` of `file` of the subject ([`placed`]).
    pub fn placed(
        self,
        judging: &Judging,
        overlay: &Overlay,
        file: &Path,
        place: &Place,
        telling: &mut dyn Telling,
    ) -> Result<Option<Answer>, Vec<Diagnosis>> {
        let (subject, verdicts) = self.taken(telling);
        let cache = verdicts.as_ref();
        let placed = placed(
            judging,
            subject,
            file,
            (place.line, place.column),
            overlay,
            cache,
            &mut |progress| telling.step(progress, cache),
        );
        telling.ended(match &placed {
            Err(diagnostics) => Ended::of(diagnostics),
            Ok(placed) => placed.ended,
        });

        placed.map(|placed| placed.answer)
    }

    /// Every span of `file` of the subject the compiler classes ([`classed`]).
    pub fn classed(
        self,
        judging: &Judging,
        overlay: &Overlay,
        file: &Path,
        telling: &mut dyn Telling,
    ) -> Result<Vec<Classed>, Vec<Diagnosis>> {
        let (subject, verdicts) = self.taken(telling);
        let cache = verdicts.as_ref();
        let classed = classed(judging, subject, file, overlay, cache, &mut |progress| {
            telling.step(progress, cache)
        });
        telling.ended(match &classed {
            Err(diagnostics) => Ended::of(diagnostics),
            Ok(classed) => classed.ended,
        });

        classed.map(|classed| classed.answer)
    }

    /// What `path` names in the subject's scope ([`described`]).
    pub fn described(
        self,
        judging: &Judging,
        overlay: &Overlay,
        path: &Global,
        telling: &mut dyn Telling,
    ) -> Result<Option<Described>, Vec<Diagnosis>> {
        let (subject, verdicts) = self.taken(telling);
        let cache = verdicts.as_ref();
        let described = described(judging, subject, path, overlay, cache, &mut |progress| {
            telling.step(progress, cache);
        });
        telling.ended(match &described {
            Err(diagnostics) => Ended::of(diagnostics),
            Ok(_) => Ended::Done,
        });

        described
    }

    /// What `path` names in the subject's scope, a declaration, a module or both, or why it names nothing ([`referent`]), `telling` told of the compile as it goes.
    pub fn referent(
        self,
        judging: &Judging,
        overlay: &Overlay,
        path: &Global,
        telling: &mut dyn Telling,
    ) -> Result<Result<Referent, Option<Unresolved>>, Vec<Diagnosis>> {
        let (subject, verdicts) = self.taken(telling);
        let cache = verdicts.as_ref();
        let referent = referent(judging, subject, path, overlay, cache, &mut |progress| {
            telling.step(progress, cache);
        });
        telling.ended(match &referent {
            Err(diagnostics) => Ended::of(diagnostics),
            Ok(_) => Ended::Done,
        });

        referent
    }
}

/// `wonder --tests [SUBJECT]`: every test `selection` declares, one path per line, in declaration order — the library's, then each executable's, when it is the governing package entire. Nothing executes, and a package with no tests answers with nothing and exit 0. `telling` is told as [`check()`](crate::check())'s is.
pub fn wonder_tests(
    judging: &Judging,
    selection: Selection,
    telling: &mut dyn Telling,
) -> Result<(), CompileError> {
    let overlay = Overlay::default();

    let mut listed = Ok(());
    for asked in Asked::every(selection)? {
        let records = asked.tests(judging, &overlay, telling);
        match records {
            Ok(records) => {
                if !records.is_empty() {
                    telling.answering();
                }
                records
                    .iter()
                    .for_each(|record| answer(format_args!("{}\n", record.path)));
            }
            Err(error) => {
                listed = Err(error);
                break;
            }
        }
    }
    listed
}

/// What `wonder --stage` reprints a rung of: a program, at any rung, or a library through one of its files or a loose module, at the rungs a unit has.
pub enum Staged {
    Program(Program),
    Library(Library),
    Module(LooseModule),
}

/// What `wonder --name` and its views ask in: a program's scope, a library's, a loose module's, or the prelude's alone, which a question with no subject asks in outside every package.
pub enum Scope {
    Program(Program),
    Library(Library),
    Module(LooseModule),
    Prelude,
}

impl Scope {
    /// The question asked in this scope.
    fn asked(self) -> Result<Asked, Box<Report>> {
        Ok(match self {
            Self::Program(program) => Asked::about_program(program)?,
            Self::Library(library) => Asked::about_library(library),
            Self::Module(module) => Asked::about_module(module),
            Self::Prelude => Asked::about_the_prelude(),
        })
    }
}

/// `wonder --stage STAGE [SUBJECT]` at a rung a unit has: the rung of what `staged` is, a program's as [`wonder_stage`] answers it, and a library's or a loose module's its unit's, reprinted, to stdout. What is to be said beside the rendering comes back, as [`wonder_stage`] hands it: of a unit, the report of each item of it that was not read. `telling` is told as [`check()`](crate::check())'s is.
pub fn wonder_unit_stage(
    judging: &Judging,
    rung: UnitRung,
    staged: Staged,
    telling: &mut dyn Telling,
) -> Result<Vec<Diagnosis>, CompileError> {
    let overlay = Overlay::default();

    match staged {
        Staged::Program(program) => wonder_stage(judging, Rung::Unit(rung), program, telling),
        Staged::Library(library) => library_stage(judging, rung, library, &overlay, telling),
        Staged::Module(module) => module_stage(judging, rung, module, &overlay, telling),
    }
}

/// `wonder --stage STAGE [SUBJECT]` of a program: the rung of what `program` is, reprinted by the driver's own rendering, to stdout. `telling` is told as [`check()`](crate::check())'s is.
///
/// What stopped the compilation past the rung comes back, for the caller to say beside the rendering: a rung the driver emitted is an answer, a later failure does not unmake it, and a pipeline reading the rendering is unaffected by what is said beside it.
pub fn wonder_stage(
    judging: &Judging,
    rung: Rung,
    program: Program,
    telling: &mut dyn Telling,
) -> Result<Vec<Diagnosis>, CompileError> {
    let refusal = not_a_program(program.entry());
    let asked = Asked::about_program(program)?;

    // The rung is the answer and goes to stdout, where the driver emits it: once every unit the program stands on is compiled, and before anything downstream of the rung is.
    let shown = |text: &str| answer(format_args!("{text}\n"));
    match asked.staged(judging, &Overlay::default(), rung, shown, telling) {
        Ok(rendering) => Ok(rendering.diagnostics),
        Err(Refusal::Unit) => Err(refusal.into()),
        Err(Refusal::Unanswered(unanswered)) => Err(unanswered_rung(rung, unanswered)),
    }
}

/// Why the rung `rung` went unanswered, in the words its reader is refused with.
fn unanswered_rung(rung: Rung, unanswered: Unanswered) -> CompileError {
    match unanswered {
        Unanswered::Diagnostics(diagnostics) => stopped(diagnostics),
        Unanswered::Lowered => no_lowering(rung),
    }
}

/// The refusal of a rung a lowering makes, `text` or `core`, asked of Curios/Core, which is lowered by nothing.
fn no_lowering(rung: Rung) -> CompileError {
    let name = rung.name();

    Refused::of("no such rung")
        .stating(format_args!(
            "`{name}` is a lowering's rung, and Curios/Core is lowered by nothing"
        ))
        .stating("its rungs begin at `core-elab`")
        .about_named(name)
        .into()
}

/// `wonder --name PATH --stage STAGE [SUBJECT]`: the declaration `path` names in `scope`, at a rung a unit has, to stdout — the block `--name` answers with, without the source it holds there, then, a blank line before, its part of the rung, printed as the rung prints its whole (`named_unit_stage`). A path that names nothing in scope is refused, as `core` is of a unit in scope's declaration, with the command that asks it of the file that holds it. What the block's count of witnesses may be short of comes back, for the caller to say beside the answer. `telling` is told as [`check()`](crate::check())'s is.
pub fn wonder_named_stage(
    judging: &Judging,
    scope: Scope,
    path: &Global,
    rung: UnitRung,
    telling: &mut dyn Telling,
) -> Result<Vec<Diagnosis>, CompileError> {
    viewed(path)?;
    let reader = telling.reader();
    let staged =
        scope
            .asked()?
            .named_unit_staged(judging, &Overlay::default(), path, rung, telling);

    match staged {
        Ok(Some((described, part))) => {
            telling.answering();
            answer(format_args!(
                "{}\n",
                block(&described, None).rendered(Kind::Declaration, &reader)
            ));
            // A rung's printer may close its text on a line of its own or not; the answer closes each part on one.
            let part = part.trim_end_matches('\n');
            if !part.is_empty() {
                answer(format_args!("\n{part}\n"));
            }
            Ok(short_of(&described))
        }
        Ok(None) => Err(unknown_declaration(path, None)),
        Err(UnitPartRefusal::Unanswered(unanswered)) => {
            Err(unanswered_rung(Rung::Unit(rung), unanswered))
        }
        Err(UnitPartRefusal::Kept { file }) => {
            let refused = Refused::of("not the subject's own")
                .stating("`core` is the subject's own lowering, and a unit in scope keeps none")
                .about_named(path.faithful().to_string());
            Err(match file {
                Some(file) => Box::new(refused.trying(format!(
                    "curios wonder --name {} --stage core {}",
                    path.faithful(),
                    file.display()
                ))),
                None => refused,
            }
            .into())
        }
    }
}

/// `wonder --name PATH --stage STAGE [SUBJECT]` at a rung past a unit's: [`wonder_named_stage`]'s answer of the declaration `path` names in `program`'s scope, its part read off the program it compiles to.
pub fn wonder_named_part(
    judging: &Judging,
    program: Program,
    path: &Global,
    rung: PartRung,
    telling: &mut dyn Telling,
) -> Result<(), CompileError> {
    viewed(path)?;
    let reader = telling.reader();
    let refusal = not_a_program(program.entry());
    let staged = Scope::Program(program).asked()?.named_part(
        judging,
        &Overlay::default(),
        path,
        rung,
        telling,
    );

    match staged {
        Ok(Some((described, part))) => {
            telling.answering();
            answer(format_args!(
                "{}\n",
                block(&described, None).rendered(Kind::Declaration, &reader)
            ));
            // A rung's printer may close its text on a line of its own or not; the answer closes each part on one.
            let part = part.trim_end_matches('\n');
            if !part.is_empty() {
                answer(format_args!("\n{part}\n"));
            }
            Ok(())
        }
        Ok(None) => Err(unknown_declaration(path, None)),
        Err(PartRefusal::Diagnostics(diagnostics)) => Err(stopped(diagnostics)),
        Err(PartRefusal::Witness) => Err(no_path(
            path,
            &format!("`{}`, a program's rung,", Rung::Part(rung).name()),
        )),
        Err(PartRefusal::Unit) => Err(refusal.into()),
    }
}

/// [`wonder_stage`] for a library: its unit's rung, reprinted, to stdout. The file the library was selected through is the one whose text the `text` rung reprints, and its header where it was selected through none.
fn library_stage(
    judging: &Judging,
    rung: UnitRung,
    library: Library,
    overlay: &Overlay,
    telling: &mut dyn Telling,
) -> Result<Vec<Diagnosis>, CompileError> {
    let file = asked_through(&library)?;
    let verdicts = Verdicts::at(library.cabinet.clone());

    telling.asked(&library.named(), Some(&library.manifest));
    let reached = unit_stage(
        judging,
        library.units,
        &Origin::File(file),
        overlay,
        Some(&verdicts),
        rung,
        &mut |progress| telling.step(progress, Some(&verdicts)),
    );

    answered_rung(rung, reached, telling)
}

/// [`wonder_stage`] for a loose module: its unit's rung, reprinted, to stdout, as a library's is — its own text the one the `text` rung reprints, a file's or the text read where it was admitted — and a module of Curios/Core's at `core-elab`, the one rung it has. No cabinet files a loose module, so nothing is read from one.
fn module_stage(
    judging: &Judging,
    rung: UnitRung,
    module: LooseModule,
    overlay: &Overlay,
    telling: &mut dyn Telling,
) -> Result<Vec<Diagnosis>, CompileError> {
    let through = origin_of(module.entry(), Some(module.read()));

    telling.asked(&module.named(), None);
    let reached = match through.written() {
        WrittenIn::Program => unit_stage(
            judging,
            ScopedUnit {
                scope: Vec::new(),
                unit: module.unit(),
            },
            &through,
            overlay,
            None,
            rung,
            &mut |progress| telling.step(progress, None),
        ),
        WrittenIn::CoreText => {
            core_text_unit_stage(judging, &through, overlay, rung, &mut |progress| {
                telling.step(progress, None)
            })
        }
    };

    answered_rung(rung, reached, telling)
}

/// A unit's rung `rung` as `reached`, to stdout where it was, `telling` told how the compile ended, and what is to be said beside it.
fn answered_rung(
    rung: UnitRung,
    reached: Result<UnitRendering, Unanswered>,
    telling: &mut dyn Telling,
) -> Result<Vec<Diagnosis>, CompileError> {
    telling.ended(match &reached {
        Ok(rendering) => Ended::of(&rendering.diagnostics),
        Err(Unanswered::Diagnostics(diagnostics)) => Ended::of(diagnostics),
        Err(Unanswered::Lowered) => Ended::Done,
    });

    let UnitRendering { text, diagnostics } =
        reached.map_err(|unanswered| unanswered_rung(Rung::Unit(rung), unanswered))?;
    telling.answering();
    answer(format_args!("{text}\n"));

    Ok(diagnostics)
}

/// The file of `library` a question about one file is about: the one it was selected through, or its header, which leads the files a library is written in.
fn asked_through(library: &Library) -> Result<PathBuf, CompileError> {
    match &library.through {
        Some(file) => Ok(file.clone()),
        None => Ok(library.declared_files()?.into_iter().next().expect(
            "a library is mounted from its header, which leads the files it is written in",
        )),
    }
}

/// A place as a report closes on one and a question is asked of one: the file, spelled from where the reader stands, or [`STDIN_NAME`] for the text on standard input; then a line and a column, each counted from one, the column in scalar values.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Place {
    pub file: String,
    pub line: usize,
    pub column: usize,
}

impl Place {
    /// The subject the place's file is, as a command line writes one: `-` for standard input.
    pub fn subject(&self) -> &str {
        match self.file == STDIN_NAME {
            true => "-",
            false => &self.file,
        }
    }
}

/// Read from the right, so a file whose path holds a colon reads too.
impl FromStr for Place {
    type Err = String;

    fn from_str(written: &str) -> Result<Self, String> {
        let counted = |number: &str| number.parse::<usize>().ok().filter(|number| *number > 0);
        let mut parts = written.rsplitn(3, ':');
        let (column, line, file) = (parts.next(), parts.next(), parts.next());

        line.zip(column)
            .zip(file.filter(|file| !file.is_empty()))
            .and_then(|((line, column), file)| {
                Some(Place {
                    file: file.to_string(),
                    line: counted(line)?,
                    column: counted(column)?,
                })
            })
            .ok_or_else(|| {
                "a place is a file, a line and a column, each from one, as a report closes on one, as in `app.crs:12:5`".to_string()
            })
    }
}

/// `wonder --at FILE:LINE:COLUMN`: what stands at `place`, `staged` being what its file is admitted as, to stdout ([`placed`]) — for a name, the block a declaration is answered with, its source the one entry on it, opened on the path it is exposed at; for a term no name stands at, a block of what is written there, quoted at its place — and refused where nothing stands there, as a path that names nothing is. The block names the command that lists a declaration's witnesses where it has any, asked in the scope of the place's file. What its count of them may be short of comes back, for the caller to say beside the answer. `telling` is told as [`check()`](crate::check())'s is.
pub fn wonder_at(
    judging: &Judging,
    staged: Staged,
    place: &Place,
    telling: &mut dyn Telling,
) -> Result<Vec<Diagnosis>, CompileError> {
    let overlay = Overlay::default();
    let reader = telling.reader();
    let (asked, file) = asked_about(staged)?;

    let placed = asked.placed(judging, &overlay, &file, place, telling);
    let answered = match placed {
        Ok(Some(answered)) => {
            telling.answering();
            answered
        }
        Ok(None) => return Err(nothing_at(place)),
        Err(diagnostics) => return Err(stopped(diagnostics)),
    };
    // A declaration and a module are answered whole; anything else is a place with what is known of it.
    let (about, said, kind) = match &answered.stands {
        Stands::Declaration {
            described, brought, ..
        } => {
            answer(format_args!(
                "{}\n",
                drawn(
                    described,
                    brought.as_deref(),
                    listing(&described.asked, Some(place.subject())),
                    &reader
                )
            ));

            return Ok(short_of(described));
        }
        Stands::Module { path, place: at } => {
            let about = match at {
                Some(at) => About::Place(at.clone()),
                None => About::Named(path.clone()),
            };
            let report = Report::about(about, Said::line(path))
                .stating("module")
                .trying(naming(path, place.subject()));
            answer(format_args!("{}\n", report.rendered(Kind::Module, &reader)));

            return Ok(Vec::new());
        }
        Stands::Local { name, bound, .. } => (
            bound.clone().unwrap_or_else(|| answered.range.clone()),
            name.clone(),
            Kind::Local,
        ),
        Stands::Field { label, bound, .. } => (
            bound.clone().unwrap_or_else(|| answered.range.clone()),
            label.clone(),
            Kind::Field,
        ),
        Stands::Term { written, .. } => (answered.range.clone(), opening(written), Kind::Term),
    };
    let report = answered.facts().into_iter().fold(
        Report::about(About::Place(about), Said::line(said)),
        |report, fact| report.stating(stated(fact)),
    );
    // A structure's field is shown within its structure, as a constructor is within its family.
    let entries = match &answered.stands {
        Stands::Field {
            declaration: Some(declaration),
            ..
        } => declaration.heading().map(|heading| heading.entry()),
        _ => None,
    };
    answer(format_args!(
        "{}\n",
        report.listing(kind, &reader, entries.as_slice())
    ));

    Ok(Vec::new())
}

/// `wonder --classes [SUBJECT]`: every span of the file the subject is asked through that the compiler classes, `staged` being what its file is admitted as, to stdout, a row a line in the order they are written ([`classed`]), four fields joined by tabs: its place as a report closes on one, its length in scalar values as a column counts them, its class by its name, and its modifiers, a space between them — `declaration` where the span is where what it names is declared, and `default-library` where what it names lies in the library the compiler was built with — or `-` where it has none, so every row splits alike. What no row covers is left to a grammar. `telling` is told as [`check()`](crate::check())'s is.
pub fn wonder_classes(
    judging: &Judging,
    staged: Staged,
    telling: &mut dyn Telling,
) -> Result<(), CompileError> {
    let overlay = Overlay::default();
    let reader = telling.reader();
    let (asked, file) = asked_about(staged)?;

    let classed = match asked.classed(judging, &overlay, &file, telling) {
        Ok(classed) => {
            telling.answering();
            classed
        }
        Err(diagnostics) => return Err(stopped(diagnostics)),
    };
    for Classed {
        span,
        class,
        declaration,
        default_library,
        ..
    } in classed
    {
        let length = span.source.text()[span.start..span.end].chars().count();
        let modifiers = [
            (declaration, "declaration"),
            (default_library, "default-library"),
        ]
        .into_iter()
        .filter_map(|(holds, modifier)| holds.then_some(modifier))
        .collect::<Vec<_>>();
        let modifiers = match modifiers.is_empty() {
            true => "-".to_string(),
            false => modifiers.join(" "),
        };
        answer(format_args!(
            "{}\t{length}\t{}\t{modifiers}\n",
            span.place(&reader),
            class.name()
        ));
    }

    Ok(())
}

/// `wonder --name PATH [SUBJECT]`: what `path` names in `scope`, to stdout — a declaration by a block holding its source as one entry, the block naming the command that lists its witnesses where it has any, `subject` as the command line wrote it, and one whose source no block shows, Curios/Core's, by its block and then its whole text; a module by a block holding an entry for each thing it exposes ([`Report::listing`]); and a facade's path, which names both, by the declaration and then the module, a blank line between, the module's block listing what it exposes beside that declaration. A path that names nothing in scope is refused. What the count of witnesses may be short of comes back, for the caller to say beside the answer. `telling` is told as [`check()`](crate::check())'s is.
pub fn wonder_name(
    judging: &Judging,
    scope: Scope,
    path: &Global,
    subject: Option<&str>,
    telling: &mut dyn Telling,
) -> Result<Vec<Diagnosis>, CompileError> {
    let reader = telling.reader();
    let named = scope
        .asked()?
        .referent(judging, &Overlay::default(), path, telling);
    let Referent {
        declaration,
        module,
    } = match named {
        Ok(Ok(named)) => {
            telling.answering();
            named
        }
        Ok(Err(unnamed)) => return Err(unknown_declaration(path, unnamed)),
        Err(diagnostics) => return Err(stopped(diagnostics)),
    };

    if let Some(described) = &declaration {
        answer(format_args!(
            "{}\n",
            drawn(
                described,
                None,
                listing(&path.faithful().to_string(), subject),
                &reader
            )
        ));
        if let (None, Some(declaration)) = (&described.stated, &described.declaration) {
            answer(format_args!("\n{}\n", declaration.written()));
        }
    }
    if let (Some(module), Some(path)) = (&module, path.qualifier()) {
        // A facade's path names both, and the module stands after the declaration, a blank line between.
        if declaration.is_some() {
            answer("\n");
        }
        answer(format_args!(
            "{}\n",
            module_block(path, module, declaration.is_some()).listing(
                Kind::Module,
                &reader,
                &module.entries
            )
        ));
    }

    Ok(declaration.iter().flat_map(short_of).collect())
}

/// `wonder --name PATH --witnesses [SUBJECT]`: the witnesses in scope the declaration `path` names takes part in, to stdout — the block `--name` answers with, an entry on it for each witness ([`Report::listing`]): its head as its author wrote it, closed as a block closes a further place, behind `;`, by where it is written, or by the module that declares it where no file holds it. A path that names nothing in scope is refused. What the listing may be short of comes back, for the caller to say beside the answer. `telling` is told as [`check()`](crate::check())'s is.
pub fn wonder_witnesses(
    judging: &Judging,
    scope: Scope,
    path: &Global,
    telling: &mut dyn Telling,
) -> Result<Vec<Diagnosis>, CompileError> {
    viewed(path)?;
    let reader = telling.reader();
    let described = declaration(judging, scope, path, telling)?;

    let entries = described
        .witnesses
        .iter()
        .flatten()
        .map(|witnessed| {
            let place = match witnessed.place() {
                Some(place) => place.place(&reader),
                None => witnessed.module.clone(),
            };

            format!("{}: {}; {place}", witnessed.name, witnessed.head())
        })
        .collect::<Vec<_>>();
    answer(format_args!(
        "{}\n",
        block(&described, None).listing(Kind::Declaration, &reader, &entries)
    ));

    Ok(short_of(&described))
}

/// What a module is answered with, a block: its path, whether its `mod` line is written `pub` — a root, which no line declares, is a module and no more — and how many names and modules it exposes ([`exposing`]), `more` saying a declaration answered before it stands at its path, closed on where its `mod` line names it, or on its path where the line is no place to open.
fn module_block(path: &Qualifier, exported: &Exported, more: bool) -> Report {
    let heading = written(&Global::Authored(*path));
    let about = match &exported.place {
        Some(place) => About::Place(place.clone()),
        None => About::Named(heading.clone()),
    };
    let module = match exported.public {
        Some(true) => "public module",
        Some(false) => "private module",
        None => "module",
    };

    Report::about(about, Said::line(heading)).stating(
        match exposing(exported.names, exported.modules, more) {
            Some(exposed) => format!("{module}, {exposed}"),
            None => module.to_string(),
        },
    )
}

/// The command that answers what `path` names, asked in the scope of `subject` as the command line wrote it.
fn naming(path: &str, subject: &str) -> String {
    format!("curios wonder --name {path} {subject}")
}

/// The command that lists the witnesses of the declaration at `path`, asked in the scope of `subject` as the command line wrote it.
fn listing(path: &str, subject: Option<&str>) -> String {
    match subject {
        Some(subject) => format!("curios wonder --name {path} --witnesses {subject}"),
        None => format!("curios wonder --name {path} --witnesses"),
    }
}

/// What is said beside an answer that counts or lists the witnesses `described` takes part in: the report of each item it may be short of ([`Described::unread`]), for the caller to say as it says what stopped a rung ([`wonder_stage`]).
fn short_of(described: &Described) -> Vec<Diagnosis> {
    errors(described.unread.to_vec())
}

/// The declaration `path` names in `scope` ([`described`]), an answer about to be written; refused where the path names nothing in scope, and where the subject stops before the answer, as a build stops.
fn declaration(
    judging: &Judging,
    scope: Scope,
    path: &Global,
    telling: &mut dyn Telling,
) -> Result<Described, CompileError> {
    let overlay = Overlay::default();

    let described = scope.asked()?.described(judging, &overlay, path, telling);
    match described {
        Ok(Some(described)) => {
            telling.answering();
            Ok(described)
        }
        Ok(None) => Err(unknown_declaration(path, None)),
        Err(diagnostics) => Err(stopped(diagnostics)),
    }
}

/// The refusal of a place where nothing stands, no name and no term, as a path that names nothing is refused ([`unknown_declaration`]).
fn nothing_at(place: &Place) -> CompileError {
    Refused::of("nothing here")
        .stating("no name or term stands at this place")
        .about_named(format!("{}:{}:{}", place.file, place.line, place.column))
        .into()
}

/// The refusal of a path that names nothing in scope: the resolver's own, `unnamed`, where the subject's lowering says why, the step that failed and the nearest name there, as a program that wrote the path is told; a bare one where it does not.
fn unknown_declaration(path: &Global, unnamed: Option<Unresolved>) -> CompileError {
    let refused = match (unnamed, path.witness_key()) {
        (Some(unnamed), _) => {
            let mut said = Said::default();
            unnamed.say(&mut said);
            Refused::saying(said)
        }
        (None, Some((concept, _))) => Refused::of("unknown witness")
            .stating("no witness in scope is declared under this name")
            .stating(format_args!(
                "`--name {} --witnesses` lists those that are",
                concept.faithful()
            )),
        (None, None) => Refused::of("unknown declaration")
            .stating("nothing in scope is declared or exported at this path"),
    };

    refused.about_named(written(path)).into()
}

/// How a report writes the path `path`: the compilation root, which joins to no text, is `/`.
fn written(path: &Global) -> String {
    match path.qualifier().is_some_and(Qualifier::is_root) {
        true => "/".to_string(),
        false => path.faithful().to_string(),
    }
}

/// Refuses a view asked of the subject's root module: a view is of a declaration, and none stands there.
fn viewed(path: &Global) -> Result<(), CompileError> {
    match path.qualifier().is_some_and(Qualifier::is_root) {
        true => Err(Refused::of("not a declaration")
            .stating("`/` is the compilation root, and a view is of a declaration")
            .about_named("/")
            .into()),
        false => Ok(()),
    }
}

/// The refusal of a view that finds a declaration's part of the program by its path, asked of the witness `path` names, which has none: `what` the view is, and a witness's rungs end at `core-elab`.
fn no_path(path: &Global, what: &str) -> CompileError {
    Refused::of("no path")
        .stating(format_args!(
            "{what} finds a declaration's part of the program by its path, and a witness has none"
        ))
        .stating("a witness's rungs end at `core-elab`")
        .about_named(path.faithful().to_string())
        .into()
}

/// What `wonder --name`, its views and `wonder --at` say of `described` first, a block: the path it is answered by, then each fact stated of it ([`Described::facts`]), a fact of several values laid over as many lines as keep each within a block's width, then `listing`, the command that lists its witnesses, where there are any to list, closed on where its name is written, or where no file holds it on the path it is declared at — and on the path it was asked by where a root no reader names declares it.
fn block(described: &Described, listing: Option<String>) -> Report {
    let about = match described.declaration.as_ref().and_then(Declaration::place) {
        Some(place) => About::Place(place.clone()),
        None if described.adopted() => About::Named(described.asked.clone()),
        None => About::Named(described.path.clone()),
    };
    let mut report = Report::about(about, Said::line(&described.asked));

    for fact in described.facts() {
        report = report.stating(stated(fact));
    }
    if let Some(listing) = listing.filter(|_| {
        described
            .witnesses
            .as_ref()
            .is_some_and(|witnesses| !witnesses.is_empty())
    }) {
        report = report.trying(listing);
    }

    report
}

/// The block of `described` ([`block`]) as `wonder --name` and `wonder --at` write it for `reader`: its source, where a block shows one, the first entry on it ([`Stated`](crate::Stated)), so the answer is what its source does not show and then its source's own words; and where a place's answer is about a bare name a `use` line brought into scope, `brought`, the line as it is written, closed by where it writes what brought the name, as a further place is.
fn drawn(
    described: &Described,
    brought: Option<&Brought>,
    listing: String,
    reader: &Style,
) -> String {
    let line = |brought: &Brought| {
        let written = &brought.line.source.text()[brought.line.start..brought.line.end];
        let written = written.strip_suffix(';').unwrap_or(written);

        format!("{written}; {}", brought.at.place(reader))
    };
    let entries = described
        .stated
        .iter()
        .map(|stated| stated.entry.clone())
        .chain(brought.map(line))
        .collect::<Vec<_>>();

    block(described, Some(listing)).listing(Kind::Declaration, reader, &entries)
}

/// A fact as a block states it: its lead, then its values, several laid over as many lines as keep each within a block's width.
fn stated(Fact { lead, values }: Fact) -> String {
    match values.as_slice() {
        [] => lead,
        [value] => format!("{lead} {value}"),
        _ => listed(&lead, &values),
    }
}

/// What a block about a term opens on: its first line as written, and an ellipsis where more follow.
fn opening(written: &str) -> String {
    let mut lines = written.lines();
    let first = lines.next().unwrap_or_default().trim_end();

    match lines.next() {
        Some(_) => format!("{first} …"),
        None => first.to_string(),
    }
}

/// `items` after `lead`, a comma between each, run over as many lines as keep each within what a fact's line holds beside the trunk, each line after the first indented under the first.
fn listed(lead: &str, items: &[String]) -> String {
    let width = MAX_LINE_WIDTH - "│  ".chars().count();
    let mut lines = Vec::new();
    let mut line = lead.to_string();
    for (position, item) in items.iter().enumerate() {
        let item = match position + 1 < items.len() {
            true => format!("{item},"),
            false => item.clone(),
        };
        if !line.trim().is_empty() && line.chars().count() + 1 + item.chars().count() > width {
            lines.push(mem::replace(&mut line, " ".to_string()));
        }
        line.push(' ');
        line.push_str(&item);
    }
    lines.push(line);

    lines.join("\n")
}

/// The question `staged` is asked as, beside the file a question about one file of it is about: the one it was selected through, a program's own entry or a loose module's text, or a library's header.
fn asked_about(staged: Staged) -> Result<(Asked, PathBuf), CompileError> {
    match staged {
        Staged::Program(program) => {
            let file = match program.through() {
                Some(module) => module.to_path_buf(),
                None => entry_file(program.entry()),
            };

            Ok((Asked::about_program(program)?, file))
        }
        Staged::Library(library) => {
            let file = asked_through(&library)?;

            Ok((Asked::about_library(library), file))
        }
        Staged::Module(module) => {
            let file = entry_file(module.entry());

            Ok((Asked::about_module(module), file))
        }
    }
}

/// The file a question about `entry`'s text names it by: the path it was given by, or `<stdin>` for what standard input held.
fn entry_file(entry: &Entry) -> PathBuf {
    match entry {
        Entry::File(path) => path.clone(),
        Entry::Supplied(supplied) => supplied
            .path
            .clone()
            .unwrap_or_else(|| PathBuf::from(STDIN_NAME)),
    }
}

/// `wonder --name PATH --footprint [SUBJECT]`: what the program holds of each function of the text of the declaration `path` names, to stdout — the block `--name` answers with, without the source it holds there, then a row for each function in the order the declaration writes them, each heap twin under its function: its hint (`-` for none), what became of it, the bytes its bodies weigh in the emitted module, the values they rebuild in place and the ones they could have and did not, `-` for a function with no body of its own ([`Row`]). Five tab-separated fields a row, so `awk -F'\t' '$2 == "absorbed"'` is a whole question and a diff of two runs a diff of two files. Then, past a blank line, a line of three fields for each value they did not: the function, the construction and the value it would have been written into as `--stage cps-optm` names them, and what refused it. A path that names nothing in scope is refused, as a subject written as a module is, which has no program. `telling` is told as [`check()`](crate::check())'s is.
pub fn wonder_footprint(
    judging: &Judging,
    program: Program,
    path: &Global,
    telling: &mut dyn Telling,
) -> Result<(), CompileError> {
    viewed(path)?;
    let reader = telling.reader();
    let refusal = not_a_program(program.entry());
    let asked = Asked::about_program(program)?;

    match asked.footprinted(judging, &Overlay::default(), path, telling) {
        Ok(Some((described, rows))) => {
            telling.answering();
            answer(format_args!(
                "{}\n\n",
                block(&described, None).rendered(Kind::Declaration, &reader)
            ));
            let field = |field: Option<usize>| field.map_or("-".to_string(), |n| n.to_string());
            for row in &rows {
                answer(format_args!(
                    "{}\t{}\t{}\t{}\t{}\n",
                    row.label.as_deref().unwrap_or("-"),
                    row.fate,
                    field(row.bytes),
                    field(row.rebuilds),
                    field(row.refused.as_ref().map(Vec::len))
                ));
            }
            // A heap twin's are its function's own, said once.
            let mut refused = rows
                .iter()
                .filter(|row| row.fate != Fate::HeapTwin)
                .flat_map(|row| &row.refused)
                .flatten()
                .peekable();
            if refused.peek().is_some() {
                answer(format_args!("\n"));
            }
            for (function, write) in refused {
                answer(format_args!(
                    "{}\t{} into {}\t{}\n",
                    function.as_deref().unwrap_or("-"),
                    write.built,
                    write.into,
                    write.because
                ));
            }
            Ok(())
        }
        Ok(None) => Err(unknown_declaration(path, None)),
        Err(Unfooted::Unit) => Err(refusal.into()),
        Err(Unfooted::Witness) => Err(no_path(path, "a footprint")),
        Err(Unfooted::Diagnostics(diagnostics)) => Err(stopped(diagnostics)),
    }
}

/// `wonder --false [SUBJECT]`: whether the checkers admit the program's closing term at `False`, to stdout — a block headed by the verdict, a fact for what each checker the subject meets made of it, and closed on who refused it, then every refusal as its checker reports it, rendered for the answer's reader as a check's refusals are ([`Put::rendered`]). Exit 0 once the question is answered, whichever way it went; a subject that does not lower or read was put to no checker, and stops the question as it stops a build.
pub fn wonder_false(
    judging: &Judging,
    program: Program,
    telling: &mut dyn Telling,
) -> Result<(), CompileError> {
    let reader = telling.reader();
    let refusal = not_a_program(program.entry());
    let asked = Asked::about_program(program)?;

    match asked.falsified(judging, &Overlay::default(), telling) {
        Ok(put) => {
            telling.answering();
            answer(put.rendered(&reader));
            Ok(())
        }
        Err(Unput::Unit) => Err(refusal.into()),
        Err(Unput::Diagnostics(diagnostics)) => Err(stopped(diagnostics)),
    }
}

/// What stopped a question before it could answer, classified as the compile path classifies a build's failure — so goals alone are the incomplete state that exits 2, and anything refused beside them the failure that exits 1. The refusals come first, which is how a mixed failure says which reports are which; it renders as the reports did, a blank line between each.
fn stopped(diagnostics: Vec<Diagnosis>) -> CompileError {
    let (refused, goals): (Vec<_>, Vec<_>) = diagnostics
        .into_iter()
        .partition(|diagnostic| diagnostic.severity != Severity::Goal);
    let failures = refused.len();
    let reports = refused
        .into_iter()
        .chain(goals)
        .map(|diagnostic| diagnostic.report)
        .collect::<Vec<_>>();

    match failures {
        0 => CompileError::Incomplete(reports),
        failures if failures == reports.len() => CompileError::Failure(reports),
        failures => CompileError::Mixed { reports, failures },
    }
}

/// A file the question can be about: one the disk holds. A path that cannot be read is "no such subject" — the question could not be asked, and the exit says so — refused by the command line before placement reads it, in the words the read would have failed with. Placement would otherwise take a missing file under a package for a module of its library, and the question would be answered about the library. The server never comes through here: a document an editor holds may not be on disk yet, which is why the check is the command line's and not `Asked`'s.
pub fn file_subject(path: PathBuf) -> Result<PathBuf, Box<Report>> {
    let readable = fs::metadata(&path).and_then(|metadata| match metadata.is_dir() {
        true => Err(io::Error::from(io::ErrorKind::IsADirectory)),
        false => Ok(()),
    });

    match readable {
        Ok(()) => Ok(path),
        Err(error) => Err(Box::new(LoadError::Read { path, error }.report())),
    }
}

/// Where the text of `entry` comes from, as the engine reads it: the text read where its subject was admitted, a file's as `read`, or a file nothing has read.
fn origin_of(entry: &Entry, read: Option<&Arc<Source>>) -> Origin {
    match (entry, read) {
        (Entry::Supplied(supplied), _) => Origin::Text {
            source: supplied.source(),
            written: supplied.written,
        },
        (Entry::File(path), Some(source)) => Origin::Held {
            path: path.clone(),
            source: Arc::clone(source),
        },
        (Entry::File(path), None) => Origin::File(path.clone()),
    }
}

/// What a command that needs a program says of `entry` written as a module: it has no final term, so there is no program to compile.
pub fn not_a_program(entry: &Entry) -> Box<Report> {
    let text = match entry {
        Entry::File(_) => "file",
        Entry::Supplied(_) => "text",
    };

    entry.about(
        Refused::of("not a program")
            .stating(format_args!("this {text} is written as a module"))
            .stating("it has no final term to compile a program from"),
    )
}
