//! The fold with the fixed prelude in front of it.
//!
//! **The half that knows no particular predecessors is [`compile_entrypoint`], and it stays that way.** It takes a [`Predecessors`] and cannot tell which unit is `/std`; nothing here changes that, and nothing there calls anything here. What this module adds is the *standard* predecessors — the ones every product puts in scope — so that the answer to "what does a Curios program get for free" is written once rather than by the native product, the browser product and this crate's own tests each. A product may still hand the fold any predecessors it likes.
//!
//! The runner's half of a test program, `/test`, is the standard fold's too: its source is the compiler's ([`TEST_SOURCE`]), and a test compilation compiles it over the prelude's roots and closes its tail over it ([`Fold::tests`]).

#[cfg(test)]
mod tests;

use {
    crate::{
        Cache, Checked, CompileError, EntryTail, Judging, Listeners, PartRung, PartView, Progress,
        Reached, ReadElaborated, ReadLowering, ReadRefusal, Rung, Stage, Telling, TestProgram,
        Told, check_entrypoint, compile_entrypoint, compile_subject, compile_unit, compile_units,
        declared_test_paths, enter_core_text, lower_from_anf, lower_subject,
    },
    curios_abi::ForeignStore,
    curios_common::{Qualifier, Source, SourceName},
    curios_document::Documentation,
    curios_module::{PreparedText, RootSource, SYNTAX, UnitSource, document_unit},
    curios_prelude::{root_prefixes, with_prelude},
    curios_unit::{Predecessors, Unit},
    std::{path::Path, sync::Arc},
};

/// `/test`'s source: the runner's half of a test program — what selects the test the runner named and hands it each check that failed — which a test compilation alone links, for its tail alone.
const TEST_SOURCE: &str = include_str!("standard/test.crs");

/// `/test`, compiled over `roots`, the prelude's: the unit a test program's tail is closed over, and nothing else is compiled over ([`EntryTail::Test`]). Filed nowhere: its source is the compiler's, which a filed payload's header names, and what it is compiled over is among the units the payload's record names, so a payload is believed without it.
fn runner(judging: &Judging, roots: Predecessors<'_>) -> Result<Unit, CompileError> {
    let name = SourceName::of(SYNTAX.roots.test, Path::new("test.crs"))
        .expect("`/test` and `test.crs` are plain names");
    let source = Source::named(name, TEST_SOURCE);
    let root = RootSource::supplied_module(SYNTAX.roots.test, &source)
        .map_err(|error| CompileError::Failure(vec![error.report()]))?;

    compile_unit(
        judging,
        roots,
        &SYNTAX,
        &UnitSource::mounted(&root),
        None,
        &|_| {},
        Telling::default(),
    )
}

/// Compile `entrypoint` against the fixed prelude — the two units every product path puts in scope, `/sys` then `/std`.
///
/// Reports no progress. Every caller of this one is a test, a measurement, an embedder or the browser, none of which narrates; the CLI folds its units through a [`Fold`] instead.
pub fn compile_with_prelude<O>(
    judging: &Judging,
    entrypoint: &curios_surface::Entrypoint,
    loader: &curios_module::RootSource,
    observe: O,
) -> Result<(curios_wasm::Module, ForeignStore), CompileError>
where
    O: FnMut(Stage<'_>),
{
    Fold::new(judging, &[], None).compile(entrypoint, loader, observe, |_| {})
}

/// The standard fold: the fixed prelude's roots, then `scope` compiled in the order given, each against everything before it, reusing what `cache` holds — what every entry point here puts in front of its subject, a program on top or a unit compiled after the scope ([`Fold::unit`]), and so what each of them is a method of.
///
/// **One value rather than three arguments, because the three are one decision.** Every entry point takes how each declaration is judged, the scope and the cache and means the same thing by them; what varies is the subject compiled on top. Spelled apart, that decision would be restated at every call and push the entry points past the argument count a signature carries.
///
/// **The order *is* the dependency order.** Nothing here resolves or sorts one, because deciding the predecessors is the caller's job and only the shape of the standard ones is settled here. A unit naming a prefix mounted after it fails as an unbound name, which is what a positional order costs and what a manifest's declared dependencies replace.
#[derive(Clone, Copy)]
pub struct Fold<'a> {
    judging: &'a Judging,
    /// The units every subject of the fold is compiled after, in the order given.
    scope: &'a [RootSource],
    cache: Option<&'a dyn Cache>,
    /// Told the subject's lowering — the unit's compiled after the scope, or the program's on top — as soon as it is made or restored. See [`Fold::reading`].
    read: Option<ReadLowering<'a>>,
    /// Told the subject's declarations as elaboration established them. See [`Fold::elaborating`].
    elaborated: Option<ReadElaborated<'a>>,
    /// Told the subject's findings where it is a unit and its compile is refused. See [`Fold::refusing`].
    refused: Option<ReadRefusal<'a>>,
}

impl<'a> Fold<'a> {
    /// `scope`, each judged as `judging` states, reusing what `cache` holds — `None` compiles every one, as does a fold asked for a declaration's judgments, which a unit taken from a cache would leave unjudged ([`Judgments`](crate::Judgments)).
    pub fn new(
        judging: &'a Judging,
        scope: &'a [RootSource],
        cache: Option<&'a dyn Cache>,
    ) -> Self {
        Self {
            judging,
            scope,
            cache: cache.filter(|_| judging.judgments.is_none()),
            read: None,
            elaborated: None,
            refused: None,
        }
    }

    /// This fold, telling `read` its subject's lowering as soon as it is made or restored, whatever the subject's compile goes on to conclude (`ReadLowering`): the unit's where the subject is one compiled after the scope ([`Fold::unit`]), and the program's where one is compiled on top.
    ///
    /// **One fold answers both questions.** A question about what a file writes is answered from the lowering of the check that compiled it, so a check is one fold, and a subject that is refused answers as one that compiles.
    pub fn reading(self, read: ReadLowering<'a>) -> Self {
        Self {
            read: Some(read),
            ..self
        }
    }

    /// This fold, telling `elaborated` its subject's declarations as elaboration established them, whatever its compile concluded (`ReadElaborated`): the unit's module made or restored, with its certifier's record, or where it is refused the declarations that elaborated.
    ///
    /// **The check that answers a file answers what its elaboration established.** A question about a place reads a declaration of the subject's own off it, its type and, where the subject was judged, its totality, as a unit in scope is read off its own.
    pub fn elaborating(self, elaborated: ReadElaborated<'a>) -> Self {
        Self {
            elaborated: Some(elaborated),
            ..self
        }
    }

    /// This fold, telling `refused` the findings of its subject where the subject is a unit and its compile is refused (`ReadRefusal`): what a question about a library reports beside its refusal, as a program's findings are reported beside its verdict ([`Checked`]).
    pub fn refusing(self, refused: ReadRefusal<'a>) -> Self {
        Self {
            refused: Some(refused),
            ..self
        }
    }

    /// Compile `entrypoint` on top of the fold, through to the emitted module.
    pub fn compile<O, P>(
        self,
        entrypoint: &curios_surface::Entrypoint,
        loader: &RootSource,
        observe: O,
        progress: P,
    ) -> Result<(curios_wasm::Module, ForeignStore), CompileError>
    where
        O: FnMut(Stage<'_>),
        P: FnMut(Progress<'_>),
    {
        let mut observe = observe;

        self.under_entry(progress, |predecessors, stand_in, progress| {
            compile_entrypoint(
                self.judging,
                predecessors,
                &SYNTAX,
                &entry_source(entrypoint, loader, stand_in),
                self.cache,
                EntryTail::Program,
                Told {
                    observe: &mut observe,
                    read: self.read,
                    elaborated: self.elaborated,
                    progress,
                },
            )
            .map(TestProgram::built)
        })
    }

    /// [`Fold::compile`] asked for the one rung `rung`, read by `read` where the driver emits it: what was read of it, beside how the compile went on past it, or why the compile stopped before it.
    ///
    /// A unit rung is reached by [`Fold::check`], which stops where the verdicts stop: what follows erasure is the back half (`lower_from_anf`), which refuses nothing, so a failure past a unit rung is one the check meets, and a rung before the back half waits for none of it.
    pub fn rung<P, T>(
        self,
        entrypoint: &curios_surface::Entrypoint,
        loader: &RootSource,
        rung: Rung,
        read: impl FnOnce(Stage<'_>) -> T,
        progress: P,
    ) -> Reached<T>
    where
        P: FnMut(Progress<'_>),
    {
        let mut read = Some(read);
        let mut made = None;
        let observe = |stage: Stage<'_>| {
            if stage.rung() == rung
                && let Some(read) = read.take()
            {
                made = Some(read(stage));
            }
        };
        let compiled = match rung {
            Rung::Unit(_) => self
                .check(entrypoint, loader, EntryTail::Program, observe, progress)
                .and_then(|checked| checked.verdict)
                .map(|_| ()),
            Rung::Part(_) => self
                .compile(entrypoint, loader, observe, progress)
                .map(|_| ()),
        };

        Reached::of(made, compiled)
    }

    /// [`Fold::rung`] of the part rung `rung`, read by `read` off what the rung holds as a declaration's part is read off it.
    pub fn part<P, T>(
        self,
        entrypoint: &curios_surface::Entrypoint,
        loader: &RootSource,
        rung: PartRung,
        read: impl FnOnce(PartView<'_>) -> T,
        progress: P,
    ) -> Reached<T>
    where
        P: FnMut(Progress<'_>),
    {
        let mut read = Some(read);
        let mut made = None;
        let compiled = self.compile(
            entrypoint,
            loader,
            |stage| {
                if stage.rung() == Rung::Part(rung)
                    && let Some(view) = stage.part()
                    && let Some(read) = read.take()
                {
                    made = Some(read(view));
                }
            },
            progress,
        );

        Reached::of(made, compiled.map(|_| ()))
    }

    /// [`Fold::compile`] with the entry compiled as a test program: the authored tail, or a library's absence of one, replaced by the synthesized `/test/main([...])` over the tests in scope at or under any of `under` ([`EntryTail::Test`]) — which are tests of the one unit marked tested, the entry's own where `loader` is ([`RootSource::tested`]) — and closed over `/test`, compiled here over the prelude's roots. Everything else is the ordinary pipeline, certifier judgment included, and a selection meeting no test builds no program ([`TestProgram`]).
    pub fn tests<O, P>(
        self,
        entrypoint: &curios_surface::Entrypoint,
        loader: &RootSource,
        under: Vec<Qualifier>,
        observe: O,
        progress: P,
    ) -> Result<TestProgram, CompileError>
    where
        O: FnMut(Stage<'_>),
        P: FnMut(Progress<'_>),
    {
        let mut observe = observe;

        self.under_entry(progress, |predecessors, stand_in, progress| {
            // The prelude's roots lead the fold, a `std` package standing in the second's place where it takes it, since only the last root is ever withheld ([`stood_in_for`]).
            let roots = &predecessors.units()[..root_prefixes().len()];
            let runner = runner(self.judging, Predecessors::over(roots))?;

            compile_entrypoint(
                self.judging,
                predecessors,
                &SYNTAX,
                &entry_source(entrypoint, loader, stand_in),
                self.cache,
                EntryTail::Test { under, runner },
                Told {
                    observe: &mut observe,
                    read: self.read,
                    elaborated: self.elaborated,
                    progress,
                },
            )
        })
    }

    /// [`Fold::compile`] stopped where the verdicts stop: `entrypoint` lowered, elaborated and judged on top of the fold — see `check_entrypoint` — every rung it reaches, `core-elab` the last, handed to `observe`. The same fold, so a unit the cabinet already holds is reused here exactly as a compile reuses it, and one that is not is compiled and judged in full: a question about the entry is answered against the dependencies it would actually be built on.
    pub fn check<O, P>(
        self,
        entrypoint: &curios_surface::Entrypoint,
        loader: &RootSource,
        tail: EntryTail,
        observe: O,
        progress: P,
    ) -> Result<Checked, CompileError>
    where
        O: FnMut(Stage<'_>),
        P: FnMut(Progress<'_>),
    {
        let mut observe = observe;

        self.under_entry(progress, |predecessors, stand_in, progress| {
            check_entrypoint(
                self.judging,
                predecessors,
                &SYNTAX,
                &entry_source(entrypoint, loader, stand_in),
                self.cache,
                tail,
                Told {
                    observe: &mut observe,
                    read: self.read,
                    elaborated: self.elaborated,
                    progress,
                },
            )
        })
    }

    /// The Curios/Core `source` holds checked on top of the fold, as [`Fold::check`] checks a program: read over the units in scope, compiled as a unit — claiming `module` where the text closes with no term — and the term it closes with judged at the program contract and erased (`enter_core_text`). Nothing is taken from the cache or handed to it: a text of Curios/Core is loose, compiled against the prelude alone and filed nowhere.
    pub fn check_core_text<O, P>(
        self,
        source: &Arc<Source>,
        module: Qualifier,
        observe: O,
        progress: P,
    ) -> Result<bool, CompileError>
    where
        O: FnMut(Stage<'_>),
        P: FnMut(Progress<'_>),
    {
        let mut observe = observe;

        self.under_entry(progress, |predecessors, _, progress| {
            enter_core_text(
                self.judging,
                predecessors,
                &SYNTAX,
                source,
                module,
                &mut observe,
                progress,
            )
            .map(|entered| entered.linked.is_some())
        })
    }

    /// [`Fold::check_core_text`] carried through the back half as [`Fold::compile`] carries a program, every rung from `core-elab` on handed to `observe`: the module the program read from Curios/Core compiles to, or `None` for a text closing with no term, which is a module and no program.
    pub fn compile_core_text<O, P>(
        self,
        source: &Arc<Source>,
        module: Qualifier,
        observe: O,
        progress: P,
    ) -> Result<Option<(curios_wasm::Module, ForeignStore)>, CompileError>
    where
        O: FnMut(Stage<'_>),
        P: FnMut(Progress<'_>),
    {
        let mut observe = observe;

        self.under_entry(progress, |predecessors, _, progress| {
            let entered = enter_core_text(
                self.judging,
                predecessors,
                &SYNTAX,
                source,
                module,
                &mut observe,
                progress,
            )?;

            Ok(entered
                .linked
                .map(|linked| lower_from_anf(linked, &mut observe)))
        })
    }

    /// [`Fold::rung`] of the program the Curios/Core `source` holds: `None` where the text closes no program and is a unit.
    pub fn core_text_rung<P, T>(
        self,
        source: &Arc<Source>,
        module: Qualifier,
        rung: Rung,
        read: impl FnOnce(Stage<'_>) -> T,
        progress: P,
    ) -> Option<Reached<T>>
    where
        P: FnMut(Progress<'_>),
    {
        let mut read = Some(read);
        let mut made = None;
        let observe = |stage: Stage<'_>| {
            if stage.rung() == rung
                && let Some(read) = read.take()
            {
                made = Some(read(stage));
            }
        };
        // A unit rung is reached by the check, as [`Fold::rung`] reaches one.
        let compiled = match rung {
            Rung::Unit(_) => self
                .check_core_text(source, module, observe, progress)
                .map(|program| program.then_some(())),
            Rung::Part(_) => self
                .compile_core_text(source, module, observe, progress)
                .map(|compiled| compiled.map(|_| ())),
        };

        match compiled {
            Ok(None) => None,
            compiled => Some(Reached::of(made, compiled.map(|_| ()))),
        }
    }

    /// [`Fold::part`] of the program the Curios/Core `source` holds: `None` where the text closes no program and is a unit.
    pub fn core_text_part<P, T>(
        self,
        source: &Arc<Source>,
        module: Qualifier,
        rung: PartRung,
        read: impl FnOnce(PartView<'_>) -> T,
        progress: P,
    ) -> Option<Reached<T>>
    where
        P: FnMut(Progress<'_>),
    {
        let mut read = Some(read);
        let mut made = None;
        let compiled = self.compile_core_text(
            source,
            module,
            |stage| {
                if stage.rung() == Rung::Part(rung)
                    && let Some(view) = stage.part()
                    && let Some(read) = read.take()
                {
                    made = Some(read(view));
                }
            },
            progress,
        );

        match compiled {
            Ok(None) => None,
            compiled => Some(Reached::of(made, compiled.map(|_| ()))),
        }
    }

    /// The unit the Curios/Core `source` holds reads to, compiled on top of the fold as [`Fold::check_core_text`] compiles it, handed to `then` with the prelude's roots before it: what a question about what a text declares reads.
    pub fn core_text_unit<P, T>(
        self,
        source: &Arc<Source>,
        module: Qualifier,
        progress: P,
        then: impl FnOnce(&[&Unit], &Unit) -> T,
    ) -> Result<T, CompileError>
    where
        P: FnMut(Progress<'_>),
    {
        self.under_entry(progress, |predecessors, _, progress| {
            let entered = enter_core_text(
                self.judging,
                predecessors,
                &SYNTAX,
                source,
                module,
                &mut |_| {},
                progress,
            )?;

            Ok(then(predecessors.units(), &entered.unit))
        })
    }

    /// The test paths of `unit`, compiled after the scope, in the order its test program schedules them — what `wonder --tests` answers for a library, which it marks tested, since a built one holds none. The same fold [`Fold::unit`] runs, read for its lowered module's tests instead of its verdicts, since its elaborated module stores its items in dependency order; nothing executes.
    pub fn test_paths<P>(self, unit: &RootSource, progress: P) -> Result<Vec<String>, CompileError>
    where
        P: FnMut(Progress<'_>),
    {
        self.unit(unit, progress, |_, _, unit| {
            let text = unit.text().expect(
                "a fold compiles units lowered from a program, and none read from Curios/Core",
            );

            Ok(declared_test_paths(text.core()))
        })
    }

    /// The fold with nothing on top: each unit of the scope lowered, elaborated, judged and erased against everything before it and the prelude, then handed to `then` as the prelude's roots in dependency order and the units produced in order — for a reader of what the scope established. Nothing executes, and nothing is told: the fold has no subject.
    pub fn units<P, T>(
        self,
        progress: P,
        then: impl FnOnce(&[&Unit], &[Unit]) -> Result<T, CompileError>,
    ) -> Result<T, CompileError>
    where
        P: FnMut(Progress<'_>),
    {
        self.groundwork(OnTop::NoUnit, progress, |groundwork, _| {
            then(&groundwork.roots, &groundwork.produced)
        })
    }

    /// The fold with `unit` compiled after the scope as its subject, told to the fold's listeners, then handed to `then` as the prelude's roots in dependency order, the units the scope produced in order, and the unit — for a reader of what the unit established, its own tables. Nothing executes.
    pub fn unit<P, T>(
        self,
        unit: &RootSource,
        progress: P,
        then: impl FnOnce(&[&Unit], &[Unit], &Unit) -> Result<T, CompileError>,
    ) -> Result<T, CompileError>
    where
        P: FnMut(Progress<'_>),
    {
        self.groundwork(OnTop::Compiled(unit), progress, |groundwork, progress| {
            let (_, compiled) = self.subject_compiled(groundwork, unit, progress)?;

            then(&groundwork.roots, &groundwork.produced, &compiled)
        })
    }

    /// The program `entrypoint` is, lowered on top of the fold and no further (`lower_subject`), handed to `then` with the term it closes with and the units in scope, the prelude's roots first: what a question about what a program writes reads, asked of no checker, so a program that would be refused answers.
    pub fn lowered<P, T>(
        self,
        entrypoint: &curios_surface::Entrypoint,
        loader: &RootSource,
        progress: P,
        then: impl FnOnce(
            &[&Unit],
            &PreparedText,
            &curios_core::Entrypoint<curios_surface::Lowered>,
        ) -> T,
    ) -> Result<T, CompileError>
    where
        P: FnMut(Progress<'_>),
    {
        self.groundwork(OnTop::NoUnit, progress, |groundwork, _| {
            let scope = groundwork.predecessors();

            lower_subject(
                Predecessors::over(&scope),
                &SYNTAX,
                &entry_source(entrypoint, loader, groundwork.stand_in()),
                None,
                self.cache,
                |text, entry| {
                    let entry = entry.expect("a program's lowering holds the term it closes with");

                    then(&scope, text, entry)
                },
            )
        })
    }

    /// `unit` lowered after the scope and no further (`lower_subject`), handed to `then` with the units in scope, the prelude's roots first: [`Fold::lowered`] for a library, whose scope is compiled as any fold compiles it and which is asked of no checker. Nothing is told, and the unit is not among the units the fold plans, since nothing of it is compiled.
    pub fn lowered_unit<P, T>(
        self,
        unit: &RootSource,
        progress: P,
        then: impl FnOnce(&[&Unit], &PreparedText) -> T,
    ) -> Result<T, CompileError>
    where
        P: FnMut(Progress<'_>),
    {
        self.groundwork(OnTop::Lowered(unit), progress, |groundwork, _| {
            let scope = groundwork.predecessors();
            let (source, offered) = groundwork.subject(unit);

            lower_subject(
                Predecessors::over(&scope),
                &SYNTAX,
                &source,
                offered,
                self.cache,
                |text, _| then(&scope, text),
            )
        })
    }

    /// The interface of `unit` — a package's library, compiled after the scope — for its consumers. The same fold [`Fold::unit`] runs, the certifier included, so a library that does not check is not documented and reports what stopped it as `run` would. The record is then made from the unit's stored tables and its sources ([`document_unit`]), whether the unit was compiled now or reused from the cabinet: no unit carries one.
    ///
    /// **The prelude's records are the ones handed over.** A unit adopts a root no consumer can name, and the prelude holds the only one: `/sys`, which a package named `std` adopts as the archived `/std` does.
    pub fn documentation<P>(
        self,
        unit: &RootSource,
        progress: P,
    ) -> Result<Documentation, CompileError>
    where
        P: FnMut(Progress<'_>),
    {
        self.groundwork(OnTop::Compiled(unit), progress, |groundwork, progress| {
            let (source, compiled) = self.subject_compiled(groundwork, unit, progress)?;
            let predecessors = groundwork
                .roots
                .iter()
                .copied()
                .chain(&groundwork.produced)
                .filter_map(Unit::text)
                .collect::<Vec<_>>();
            // Of the roots in scope alone: a root this fold withheld is the unit being documented.
            let records = prelude_documentation();
            let records = records
                .iter()
                .filter(|record| {
                    groundwork
                        .roots
                        .iter()
                        .flat_map(|root| root.mounts())
                        .any(|mount| mount.prefix == record.prefix)
                })
                .collect::<Vec<_>>();

            // A unit read from Curios/Core holds no lowering, which is what a unit is documented from, and a text of Curios/Core is compiled loose, into no fold.
            let written = compiled
                .text()
                .expect("a library is lowered from a program, and no fold holds a unit read from Curios/Core");

            // The unit's checked module and the certifier's record of it say which of its declarations are proven total.
            let documented = document_unit(
                &source,
                written,
                &predecessors,
                &records,
                compiled.core(),
                compiled.certification(),
            )
            .map_err(|error| CompileError::Failure(vec![error.report()]))?;

            Ok(documented.expect("a fold documents a library, whose source marks its mount documented"))
        })
    }

    /// The fold with an entry on top: the prelude, the scope, then `entry` over all of them, handed the fold's progress to announce itself with and followed by the event that says it finished. The entry's declarations are a unit as the ones before it are, taken from the cache or handed to it by the step itself, which knows the term that closes the program beside them.
    fn under_entry<P, E, T>(self, progress: P, entry: E) -> Result<T, CompileError>
    where
        P: FnMut(Progress<'_>),
        E: FnOnce(
            Predecessors<'_>,
            Option<&[Qualifier]>,
            &mut dyn FnMut(Progress<'_>),
        ) -> Result<T, CompileError>,
    {
        // The subject is the program on top, whose step tells the reader itself: no unit beneath it is read.
        self.groundwork(OnTop::NoUnit, progress, |groundwork, progress| {
            let predecessors = groundwork.predecessors();

            // The entry step announces itself, since what its announcement says, whether its declarations are held, is known first there; that it finished is said here, where the fold's last step ends.
            let compiled = entry(
                Predecessors::over(&predecessors),
                groundwork.stand_in(),
                progress,
            )?;
            progress(Progress::Compiled {
                unit: &Qualifier::empty(),
            });

            Ok(compiled)
        })
    }

    /// `unit`, the fold's subject, compiled over `groundwork` and told to the fold's listeners, beside the source it was compiled from.
    fn subject_compiled<'g, P>(
        self,
        groundwork: &'g Groundwork<'_>,
        unit: &'g RootSource,
        progress: &mut P,
    ) -> Result<(UnitSource<'g>, Unit), CompileError>
    where
        P: FnMut(Progress<'_>),
    {
        let (source, offered) = groundwork.subject(unit);
        let compiled = compile_subject(
            self.judging,
            Predecessors::over(&groundwork.predecessors()),
            &SYNTAX,
            (&source, offered),
            self.cache,
            &mut *progress,
            Listeners {
                read: self.read,
                elaborated: self.elaborated,
                refused: self.refused,
            },
        )?;

        Ok((source, compiled))
    }

    /// What the fold's subject is compiled over, assembled once: the fixed prelude's roots, then the scope compiled in order against them — what every method here compiles against — handed to `then` with the progress reporter for whatever follows. The one spelling of them this type exists to write once; the methods differ only in what they do with it. The plan it announces is the scope and, where the fold compiles one after it, the unit `on_top` ([`OnTop`]), so a reader's total never moves mid-run; and that unit is the fold's first where the scope is empty.
    fn groundwork<P, T>(
        self,
        on_top: OnTop<'_>,
        mut progress: P,
        then: impl FnOnce(&Groundwork<'_>, &mut P) -> Result<T, CompileError>,
    ) -> Result<T, CompileError>
    where
        P: FnMut(Progress<'_>),
    {
        let Self {
            judging,
            scope,
            cache,
            read: _,
            elaborated: _,
            refused: _,
        } = self;

        with_prelude(|prelude| {
            let prefixes = root_prefixes();
            let first = scope.first().or(on_top.unit());
            // The prelude's roots are in scope unconditionally, with one exception: a package named `std` is the standard library, by the meaning of the name. It takes the archived root's place — the root is withheld, the package is compiled over the archived unit as its baseline and sees what the root could see — and every unit after it is compiled against it, addressed in the cabinet after it. Any other unit claiming a prefix a root mounts collides with it and is refused, exactly as two source units claiming one prefix are. What this is not is a way to swap standard libraries under a dependency: a dependency means what it means against the `/std` it was compiled after, which is why the name is reserved rather than the scope made a parameter.
            let withheld = stood_in_for(&prefixes, first);
            let roots = prelude
                .iter()
                .enumerate()
                .filter(|(index, _)| withheld != Some(*index))
                .map(|(_, root)| *root)
                .collect::<Vec<_>>();

            // The unit taking a root's place sees what the root could see, and is offered the root's archived unit as its baseline — which the cache takes or declines — read for that unit's packages, so the texts a lowering over it keeps lie in the package's own files.
            let offered = withheld
                .zip(first)
                .map(|(root, first)| prelude[root].clone().read_for(first.packages()));
            let sources = scope
                .iter()
                .enumerate()
                .map(|(index, unit)| {
                    (
                        fold_source(&prefixes, withheld, index, unit),
                        offered.as_ref().filter(|_| index == 0),
                    )
                })
                .collect::<Vec<_>>();
            progress(Progress::Planned {
                units: scope.len() + usize::from(matches!(on_top, OnTop::Compiled(_))),
            });
            let produced = compile_units(
                judging,
                Predecessors::over(&roots),
                &SYNTAX,
                &sources,
                cache,
                &mut progress,
            )?;

            then(
                &Groundwork {
                    prefixes: &prefixes,
                    roots,
                    sources,
                    produced,
                    withheld,
                    offered: offered.as_ref(),
                },
                &mut progress,
            )
        })
    }
}

/// What a fold takes after its scope ([`Fold::groundwork`]): whether a unit, which is then the fold's first where the scope is empty, and whether that unit is among the units the fold plans.
#[derive(Clone, Copy)]
enum OnTop<'u> {
    /// No unit: a program, or nothing at all.
    NoUnit,
    /// `unit`, compiled as the fold's subject, and planned with the scope.
    Compiled(&'u RootSource),
    /// `unit`, lowered and compiled no further, and so not planned.
    Lowered(&'u RootSource),
}

impl<'u> OnTop<'u> {
    /// The unit the fold takes after its scope, where it takes one.
    fn unit(self) -> Option<&'u RootSource> {
        match self {
            OnTop::NoUnit => None,
            OnTop::Compiled(unit) | OnTop::Lowered(unit) => Some(unit),
        }
    }
}

/// What a fold's subject is compiled over ([`Fold::groundwork`]): the prelude's roots in scope, the fold's scope compiled after them, and the root the fold's first unit takes the place of, where it takes one.
struct Groundwork<'g> {
    /// The prefixes of the prelude's roots, in the fold's order.
    prefixes: &'g [Qualifier],
    /// The prelude's roots in scope: every one but the one the fold's first unit takes the place of.
    roots: Vec<&'g Unit>,
    /// Each unit of the scope's source, beside the baseline offered for it.
    sources: Vec<(UnitSource<'g>, Option<&'g Unit>)>,
    /// What the scope compiled to, in order.
    produced: Vec<Unit>,
    /// Which of `prefixes` the fold's first unit takes the place of.
    withheld: Option<usize>,
    /// That root's archived unit, read for the first unit's packages: the baseline offered for it.
    offered: Option<&'g Unit>,
}

impl Groundwork<'_> {
    /// Everything the subject is compiled after: the roots, then what the scope compiled to.
    fn predecessors(&self) -> Vec<&Unit> {
        self.roots.iter().copied().chain(&self.produced).collect()
    }

    /// The prefixes of the archived root the fold's first unit stands in for, where it does: what every unit of the fold, a program on top among them, is compiled over.
    fn stand_in(&self) -> Option<&[Qualifier]> {
        self.sources
            .first()
            .and_then(|(source, _)| source.stand_in())
    }

    /// `unit`'s source, compiled after the scope as the fold's subject, beside the baseline offered for it: it is the fold's first unit, and takes a root's place, where the scope is empty.
    fn subject<'u>(&'u self, unit: &'u RootSource) -> (UnitSource<'u>, Option<&'u Unit>) {
        let index = self.sources.len();

        (
            fold_source(self.prefixes, self.withheld, index, unit),
            self.offered.filter(|_| index == 0),
        )
    }
}

/// The entry's source, over the stand-in the fold's first unit is where there is one.
fn entry_source<'a>(
    entrypoint: &'a curios_surface::Entrypoint,
    loader: &'a RootSource,
    stand_in: Option<&[Qualifier]>,
) -> UnitSource<'a> {
    let source = UnitSource::entry(entrypoint, loader);
    match stand_in {
        Some(root) => source.over_stand_in(root.to_vec()),
        None => source,
    }
}

/// The source each of `units` is compiled from in a fold: over the archived root the first takes the place of, where it takes one ([`stood_in_for`]), every unit of the fold, and that first unit seeing what the root could see ([`granted_in_place`]).
///
/// **Stated once, so a unit has one address.** A unit's address is a function of its source, so the fold compiling and filing a unit, a payload's probe naming the units it was made from and the payload's filing all read their sources here, and each names a unit by the address the others do. It reads the roots' prefixes alone and restores none of the prelude, so a probe that hits pays nothing for it.
pub fn fold_sources(units: &[RootSource]) -> Vec<UnitSource<'_>> {
    let prefixes = root_prefixes();
    let withheld = stood_in_for(&prefixes, units.first());

    units
        .iter()
        .enumerate()
        .map(|(index, unit)| fold_source(&prefixes, withheld, index, unit))
        .collect()
}

/// The source `unit` is compiled from at `index` in a fold whose first unit takes the place of the root of `prefixes` at `withheld`, where it takes one: [`fold_sources`]' rule for one unit, which a fold whose subject is a unit reads for that unit apart ([`Groundwork::subject`]).
fn fold_source<'u>(
    prefixes: &[Qualifier],
    withheld: Option<usize>,
    index: usize,
    unit: &'u RootSource,
) -> UnitSource<'u> {
    let source = UnitSource::mounted(unit);
    match withheld {
        Some(root) if index == 0 => source
            .over_stand_in(vec![prefixes[root]])
            .seeing(granted_in_place(prefixes, root, unit)),
        Some(root) => source.over_stand_in(vec![prefixes[root]]),
        None => source,
    }
}

/// Which of the archived roots, claiming `roots` in the fold's order, `first`, a fold's first unit, takes the place of: the last, where `first` claims its prefix.
///
/// The first unit alone, because its predecessors are then exactly the roots before the withheld one — the ones the archived unit was compiled against — and a later unit's would not be; a package named `std` placed later in a fold collides as any other claim does. And the last root alone, because the roots after a withheld one would have been compiled against it: a claim on an earlier root — a package named `sys`, which nothing could name anyway — is left to collide with it as any claim does.
pub fn stood_in_for(roots: &[Qualifier], first: Option<&RootSource>) -> Option<usize> {
    let claims = first?.mounts();
    let (index, root) = roots.iter().enumerate().next_back()?;

    claims
        .iter()
        .any(|claim| claim.prefix == *root)
        .then_some(index)
}

/// What the unit standing in for the archived root at `withheld`, of the roots claiming `roots`, may name: every root before it, which the archived unit could see, beside whatever the unit declared itself.
///
/// The roots before it are granted whether or not the unit declared them, because the one that matters is closed: `/sys` is in no unit's default set and the standard library reaches it by declaring it, and a package's manifest cannot declare it.
pub fn granted_in_place(roots: &[Qualifier], withheld: usize, unit: &RootSource) -> Vec<Qualifier> {
    let source = UnitSource::mounted(unit);
    let mut prefixes = roots[..withheld].to_vec();
    prefixes.extend(source.declared().unwrap_or(&[]).iter().cloned());

    prefixes
}

/// The documentation record of each of the prelude's roots, in the fold's order — off the image this compiler was built with: no sources, no cabinet, nothing compiled and no unit restored.
pub fn prelude_documentation() -> Vec<Documentation> {
    curios_prelude::documentation()
}
