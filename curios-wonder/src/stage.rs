//! The `stage` query: the program's representation at one rung of the pipeline, reprinted, and a unit's — a library's or a loose module's — at the rungs a unit has; beside `--name`, the part of either that one declaration is.
//!
//! The rungs are [`Rung::ALL`], each observed exactly where the driver emits it.

use {
    crate::{
        Described, Diagnosis, Origin, Overlaid, Severity, Subject, declared_where,
        described_core_text, described_entry, described_in_text, described_unit, errors, of_error,
        open, overlaid,
    },
    curios_common::{MAX_LINE_WIDTH, Qualifier},
    curios_core::{Build, Declarations, Global, Item},
    curios_cps::held,
    curios_emit::emitted_functions,
    curios_lower::PreparedText,
    curios_pipeline::{
        Cache, EntryTail, Fold, Judging, PartRung, PartView, Progress, Reached, Rung, Stage,
        UnitRung,
    },
    curios_surface::{
        Anchors, Entrypoint, FormScope, Module, Overlay, RootSource, SYNTAX, ScopedUnit, Spellable,
        Spelling, read_module,
    },
    curios_unit::Unit,
    curios_verdict::Verdicts,
    curios_wasm::FuncName,
    std::{
        collections::{BTreeSet, HashSet},
        iter,
        path::{Path, PathBuf},
        rc::Rc,
    },
};

/// One rung, reprinted and handed on where the driver emitted it.
#[derive(Debug)]
pub struct Rendering {
    /// What stopped the compilation *after* this rung was reached, if anything. A rung the driver already emitted is an answer, and a later failure does not unmake it — the transport prints these beside the rendering rather than in place of it.
    pub diagnostics: Vec<Diagnosis>,
}

/// One rung of a unit, reprinted.
#[derive(Debug)]
pub struct UnitRendering {
    pub text: String,
    /// The report of each item of what the rung reprints that the parser could not read, which the transport prints beside the rendering as it prints a program's ([`Rendering::diagnostics`]): `text` shows such an item as written and `core` holds nothing of it.
    pub diagnostics: Vec<Diagnosis>,
}

/// Why a rung went unanswered: what a reader of any rung may be refused with.
#[derive(Debug)]
pub enum Unanswered {
    /// The program did not compile *as far as* the rung: what stopped it. A failure past the rung is not a refusal — see [`Rendering::diagnostics`].
    Diagnostics(Vec<Diagnosis>),
    /// A rung no lowering made, `text` or `core`, asked of Curios/Core, which is lowered by nothing: its rungs begin at `core-elab`.
    Lowered,
}

/// Why a program's rung could not be shown.
#[derive(Debug)]
pub enum Refusal {
    /// The subject is a unit rather than a program: it is written as a module, with no final term to compile a program from, and the rung asked for is read off a program. The rungs a unit has are [`unit_stage`]'s.
    Unit,
    Unanswered(Unanswered),
}

/// Why a declaration's part at a unit's rung could not be shown.
#[derive(Debug)]
pub enum UnitPartRefusal {
    Unanswered(Unanswered),
    /// A declaration's part at `core` is asked of a unit in scope, which keeps no lowering: asked of `file`, the one that holds it where one does, it is the subject's own.
    Kept {
        file: Option<PathBuf>,
    },
}

/// Why a declaration's part at a rung past a unit's could not be shown.
#[derive(Debug)]
pub enum PartRefusal {
    /// The subject is a unit, which has no rung past its own.
    Unit,
    /// The program did not compile as far as the rung: what stopped it.
    Diagnostics(Vec<Diagnosis>),
    /// A rung past a unit's asked of a witness: a program's rungs find a declaration's part by its path, and a witness has none, so its rungs end at `core-elab`.
    Witness,
}

/// `subject`'s representation at the rung `rung`, compiled against its units and the prelude, handed to `shown` where the driver emits it: nothing a later rung does unmakes a rung already handed on, a panic on an invariant of its own among it.
pub fn stage(
    judging: &Judging,
    subject: Subject,
    overlay: &Overlay,
    cache: Option<&Verdicts>,
    rung: Rung,
    mut shown: impl FnMut(&str),
    progress: &mut dyn FnMut(Progress<'_>),
) -> Result<Rendering, Refusal> {
    let reached = cache.map(|cache| Overlaid::over(cache, overlay));
    let cache = reached.as_ref().map(|cache| cache as &dyn Cache);
    let show = |stage: Stage<'_>| shown(&stage.to_string());

    let reached = match subject {
        Subject::Unit { .. } => return Err(Refusal::Unit),
        Subject::Entry {
            units,
            origin,
            declares,
            package,
        } => {
            let (entrypoint, loader) = open(origin, declares, package.as_ref(), overlay)
                .map_err(|diagnostics| Refusal::Unanswered(Unanswered::Diagnostics(diagnostics)))?;
            let units = overlaid(units, overlay);

            Fold::new(judging, &units, cache).rung(&entrypoint, &loader, rung, show, &mut *progress)
        }
        Subject::CoreText { origin } => {
            if let Rung::Unit(unit) = rung
                && !unit.of_core_text()
            {
                return Err(Refusal::Unanswered(Unanswered::Lowered));
            }
            let source = origin
                .read(overlay)
                .map_err(|refusal| Refusal::Unanswered(Unanswered::Diagnostics(vec![*refusal])))?;

            Fold::new(judging, &[], cache)
                .core_text_rung(&source, rung, show, &mut *progress)
                .ok_or(Refusal::Unit)?
        }
    };

    // A rung the driver emitted has been answered, whatever happens downstream of it. Asking for `core` on a program that fails to elaborate is asking what the lowering produced — which is most of why one asks — and discarding it because a later stage refused answers a question nobody put. What the transport's contract refuses is a program that stopped *before* the rung, which is exactly the case where nothing was observed.
    match reached {
        Reached::Made { then: Ok(()), .. } => Ok(Rendering {
            diagnostics: Vec::new(),
        }),
        Reached::Made {
            then: Err(error), ..
        } => Ok(Rendering {
            diagnostics: of_error(error),
        }),
        Reached::Unmade(error) => Err(Refusal::Unanswered(Unanswered::Diagnostics(of_error(
            error,
        )))),
    }
}

/// The rung `rung` of `scoped`'s unit — a library or a loose module, compiled after its scope and the prelude — asked through `through`, as its rendering. A unit has the rungs [`UnitRung`] names and no other: every rung from `anf` on is rooted at a program's entry.
///
/// **Each rung reprints what the unit holds of it, and none prints an entry.** `text` is the parse of the text asked through — a file, read through `overlay`, or the text read where it was admitted — since a unit is several files and the rung's printer reprints one. `core` is the unit's lowering, made over the units before it as a question about a place makes one, and the unit checked nowhere (`Fold::lowered_unit`). `core-elab` is its elaborated module as it stands, compiled over `cache` as a build compiles it. An item the parser could not read is told beside the first two, which a unit holding one has, and refuses the last.
pub fn unit_stage(
    judging: &Judging,
    scoped: ScopedUnit,
    through: &Origin,
    overlay: &Overlay,
    cache: Option<&Verdicts>,
    rung: UnitRung,
    progress: &mut dyn FnMut(Progress<'_>),
) -> Result<UnitRendering, Unanswered> {
    let scoped = scoped.with_overlay(overlay);
    let reached = cache.map(|cache| Overlaid::over(cache, overlay));
    let cached = reached.as_ref().map(|cache| cache as &dyn Cache);
    let rendered = match rung {
        UnitRung::Text => {
            let parsed = match through {
                Origin::File(file) => match overlay.get(file) {
                    Some(text) => Module::overlaid(file, text).map_err(|error| error.report()),
                    None => read_module(file).map_err(|error| error.report()),
                },
                Origin::Held { path, source } => {
                    Module::overlaid(path, source.text()).map_err(|error| error.report())
                }
                Origin::Text { source, .. } => {
                    Module::parse(source).map_err(|error| error.report())
                }
            };

            parsed
                .map(|module| UnitRendering {
                    text: module.printed(&SYNTAX).to_string(),
                    diagnostics: errors(module.unread()),
                })
                .map_err(|report| errors(vec![report]))
        }
        UnitRung::Core => Fold::new(judging, &scoped.scope, cached)
            .lowered_unit(&scoped.unit, &mut *progress, |scope, lowered| {
                UnitRendering {
                    text: lowered
                        .core()
                        .spelled(&dumped_over(scope.iter().map(|unit| unit.core())))
                        .to_string(),
                    diagnostics: errors(lowered.broken().reports()),
                }
            })
            .map_err(of_error),
        UnitRung::CoreElab => Fold::new(judging, &scoped.scope, cached)
            .unit(&scoped.unit, &mut *progress, |prelude, produced, unit| {
                let before = prelude
                    .iter()
                    .map(|unit| unit.core())
                    .chain(produced.iter().map(Unit::core));

                Ok(UnitRendering {
                    text: unit.core().spelled(&dumped_over(before)).to_string(),
                    // A unit holding an item that was not read is compiled to no module.
                    diagnostics: Vec::new(),
                })
            })
            .map_err(of_error),
    };

    rendered.map_err(Unanswered::Diagnostics)
}

/// The rung `rung` of a loose module of Curios/Core, read over the prelude, as its rendering: `core-elab`, the unit it reads to — the one rung a unit of Curios/Core has, since a lowering's two make nothing of a text no lowering reads ([`Unanswered::Lowered`]), and every rung from `anf` on is a program's.
pub fn core_text_unit_stage(
    judging: &Judging,
    origin: &Origin,
    overlay: &Overlay,
    rung: UnitRung,
    progress: &mut dyn FnMut(Progress<'_>),
) -> Result<UnitRendering, Unanswered> {
    if !rung.of_core_text() {
        return Err(Unanswered::Lowered);
    }

    let source = origin
        .read(overlay)
        .map_err(|refusal| Unanswered::Diagnostics(vec![*refusal]))?;

    Fold::new(judging, &[], None)
        .core_text_unit(&source, &mut *progress, |prelude, unit| UnitRendering {
            text: unit
                .core()
                .spelled(&dumped_over(prelude.iter().map(|unit| unit.core())))
                .to_string(),
            // A text of Curios/Core is read whole or refused.
            diagnostics: Vec::new(),
        })
        .map_err(|error| Unanswered::Diagnostics(of_error(error)))
}

/// What `wonder --name PATH --stage RUNG` reprints: the declaration `asked` names in `subject`'s scope, as `--name` describes it, and its part at the rung `rung`. `None` where nothing in scope is declared at `asked`.
///
/// **A declaration's part is what its text holds at the rung**, the items a type's constructors and methods lower to among them. `text` is that text parsed and reprinted. `core` is the items it lowered to in the subject's own lowering, which only the subject keeps: a unit in scope keeps none, so a declaration of one is refused with the file that holds it ([`UnitPartRefusal::Kept`]). `core-elab` is its items in the elaborated module of the unit that declares it, the subject's own compiled as the subject is. A part is printed by the printer that prints a whole module, narrowed to its items ([`Spelling::narrowed_to`]), so each reads as it reads in the whole.
pub fn named_unit_stage(
    judging: &Judging,
    subject: Subject,
    asked: &Global,
    unit: UnitRung,
    overlay: &Overlay,
    cache: Option<&Verdicts>,
    progress: &mut dyn FnMut(Progress<'_>),
) -> Result<Option<(Described, String)>, UnitPartRefusal> {
    let reached = cache.map(|cache| Overlaid::over(cache, overlay));
    let through = reached.as_ref().map(|cache| cache as &dyn Cache);

    match subject {
        Subject::Unit { scoped } => {
            let scoped = scoped.with_overlay(overlay).tested();
            let Some(described) = described_unit(judging, &scoped, asked, through, &mut *progress)
                .map_err(stopped_part)?
            else {
                return Ok(None);
            };
            let part = match unit {
                UnitRung::Text => text_part(&described)?,
                UnitRung::Core => Fold::new(judging, &scoped.scope, through)
                    .lowered_unit(&scoped.unit, &mut *progress, |scope, own| {
                        lowered_part(asked, scope, own)
                    })
                    .map_err(of_error)
                    .map_err(stopped_part)??,
                // A unit in scope answers for what it declares, whatever state the subject is in, so the subject is compiled for a declaration of its own alone.
                UnitRung::CoreElab => match Fold::new(judging, &scoped.scope, through)
                    .lowered_unit(&scoped.unit, &mut *progress, |scope, own| {
                        elaborated_part(asked, scope, own, None)
                    })
                    .map_err(of_error)
                    .map_err(stopped_part)?
                {
                    part if !part.is_empty() => part,
                    _ => Fold::new(judging, &scoped.scope, through)
                        .unit(
                            &scoped.unit,
                            &mut *progress,
                            |prelude, produced, compiled| {
                                let scope =
                                    prelude.iter().copied().chain(produced).collect::<Vec<_>>();
                                let own =
                                    compiled.text().expect("a library is lowered from its text");

                                Ok(elaborated_part(asked, &scope, own, Some(compiled.core())))
                            },
                        )
                        .map_err(of_error)
                        .map_err(stopped_part)?,
                },
            };

            Ok(Some((described, part)))
        }
        Subject::Entry {
            units,
            origin,
            declares,
            package,
        } => {
            let (entrypoint, loader) =
                open(origin, declares, package.as_ref(), overlay).map_err(stopped_part)?;
            let units = overlaid(units, overlay);
            let loader = loader.tested();
            let Some(described) = described_entry(
                judging,
                &units,
                &entrypoint,
                &loader,
                asked,
                through,
                &mut *progress,
            )
            .map_err(stopped_part)?
            else {
                return Ok(None);
            };
            let lowered = Lowered {
                judging,
                units: &units,
                through,
                entrypoint: &entrypoint,
                loader: &loader,
            };
            let part = match unit {
                UnitRung::Text => text_part(&described)?,
                UnitRung::Core => {
                    lowered.read(&mut *progress, |scope, own| lowered_part(asked, scope, own))?
                }
                // The program's own declaration is read off the program as elaborated, which its lowering does not hold.
                UnitRung::CoreElab => match lowered.read(&mut *progress, |scope, own| {
                    Ok(elaborated_part(asked, scope, own, None))
                })? {
                    part if !part.is_empty() => part,
                    _ => {
                        let checked = Fold::new(judging, &units, through)
                            .check(
                                &entrypoint,
                                &loader,
                                EntryTail::Program,
                                &mut |_| {},
                                &mut *progress,
                            )
                            .and_then(|checked| checked.verdict)
                            .map_err(of_error)
                            .map_err(stopped_part)?;

                        lowered.read(&mut *progress, |scope, own| {
                            Ok(elaborated_part(
                                asked,
                                scope,
                                own,
                                Some(&checked.program.declarations),
                            ))
                        })?
                    }
                },
            };

            Ok(Some((described, part)))
        }
        // A declaration the text writes is read off the unit it reads to, its part at `core-elab` its items there; any other is the prelude's, a text being compiled against the prelude alone.
        Subject::CoreText { origin } => {
            if !unit.of_core_text() {
                return Err(UnitPartRefusal::Unanswered(Unanswered::Lowered));
            }
            let source = origin
                .read(overlay)
                .map_err(|refusal| stopped_part(vec![*refusal]))?;
            let own = Fold::new(judging, &[], through)
                .core_text_unit(&source, &mut *progress, |prelude, unit| {
                    let described = described_in_text(prelude, unit, asked)?;
                    let name = *asked;
                    let part = unit
                        .core()
                        .spelled(&narrowed(
                            dumped_over(prelude.iter().map(|unit| unit.core())),
                            part_of(unit.core(), unit.anchors(), &name),
                        ))
                        .to_string();

                    Some((described, part))
                })
                .map_err(of_error)
                .map_err(stopped_part)?;

            match own {
                Some(own) => Ok(Some(own)),
                None => named_unit_stage(
                    judging,
                    Subject::prelude(),
                    asked,
                    unit,
                    overlay,
                    cache,
                    progress,
                ),
            }
        }
    }
}

/// What `wonder --name PATH --stage RUNG` reprints at a rung past a unit's: the declaration `asked` names in the program `subject` is, and its part at `rung`, read off the program it compiles to ([`program_part`]).
pub fn named_part(
    judging: &Judging,
    subject: Subject,
    asked: &Global,
    rung: PartRung,
    overlay: &Overlay,
    cache: Option<&Verdicts>,
    progress: &mut dyn FnMut(Progress<'_>),
) -> Result<Option<(Described, String)>, PartRefusal> {
    let reached = cache.map(|cache| Overlaid::over(cache, overlay));
    let through = reached.as_ref().map(|cache| cache as &dyn Cache);

    program_part(judging, subject, asked, rung, overlay, through, progress)
}

/// What stopped a declaration's part at a unit's rung from being read.
fn stopped_part(diagnostics: Vec<Diagnosis>) -> UnitPartRefusal {
    UnitPartRefusal::Unanswered(Unanswered::Diagnostics(diagnostics))
}

/// A program's lowering against the units it stands on, which a declaration's part is read off.
struct Lowered<'a> {
    judging: &'a Judging,
    units: &'a [RootSource],
    through: Option<&'a dyn Cache>,
    entrypoint: &'a Entrypoint,
    loader: &'a RootSource,
}

impl Lowered<'_> {
    /// What `read` makes of the program's own lowering and the units in its scope.
    fn read(
        &self,
        progress: &mut dyn FnMut(Progress<'_>),
        read: impl FnOnce(&[&Unit], &PreparedText) -> Result<String, UnitPartRefusal>,
    ) -> Result<String, UnitPartRefusal> {
        Fold::new(self.judging, self.units, self.through)
            .lowered(self.entrypoint, self.loader, progress, |scope, own, _| {
                read(scope, own)
            })
            .map_err(of_error)
            .map_err(stopped_part)?
    }
}

/// The declaration's part of a rung past a unit's, read off the program `subject` compiles to, built as a build compiles it: from `anf` to `cps-optm`, what the rung holds of the declaration's lineages, each outermost function or continuation under the chain it stands in (`curios_anf::Part`, `curios_cps::Part`); at `wasm`, the Wasm functions the emitter made of them, named off the graph it was handed. Only a program has these rungs.
fn program_part(
    judging: &Judging,
    subject: Subject,
    asked: &Global,
    rung: PartRung,
    overlay: &Overlay,
    through: Option<&dyn Cache>,
    progress: &mut dyn FnMut(Progress<'_>),
) -> Result<Option<(Described, String)>, PartRefusal> {
    if matches!(asked, Global::Witness(_)) {
        return Err(PartRefusal::Witness);
    }
    let (units, origin, declares, package) = match subject {
        Subject::Entry {
            units,
            origin,
            declares,
            package,
        } => (units, origin, declares, package),
        Subject::Unit { .. } => return Err(PartRefusal::Unit),
        Subject::CoreText { origin } => {
            return core_text_part(judging, origin, asked, rung, overlay, through, progress);
        }
    };
    let (entrypoint, loader) =
        open(origin, declares, package.as_ref(), overlay).map_err(PartRefusal::Diagnostics)?;
    let units = overlaid(units, overlay);
    // Asked as a question reads the program, with its tests, then compiled as a build compiles it.
    let loader = loader.tested();
    let Some(described) = described_entry(
        judging,
        &units,
        &entrypoint,
        &loader,
        asked,
        through,
        &mut *progress,
    )
    .map_err(PartRefusal::Diagnostics)?
    else {
        return Ok(None);
    };
    let loader = loader.built();
    let declaration = Qualifier::from(
        described
            .path
            .trim_start_matches('/')
            .split('/')
            .collect::<Vec<_>>(),
    );

    let reached = Fold::new(judging, &units, through).part(
        &entrypoint,
        &loader,
        rung,
        |view| part_of_view(view, &declaration),
        &mut *progress,
    );

    // A rung reached is an answer whatever stops the program after it, as a whole rung is.
    match reached {
        Reached::Made { read, .. } => Ok(Some((described, read))),
        Reached::Unmade(error) => Err(PartRefusal::Diagnostics(of_error(error))),
    }
}

/// [`program_part`] of a program read from Curios/Core: the declaration as `--name` answers it of the text, and its part of the rung the program the text compiles to holds.
fn core_text_part(
    judging: &Judging,
    origin: Origin,
    asked: &Global,
    rung: PartRung,
    overlay: &Overlay,
    through: Option<&dyn Cache>,
    progress: &mut dyn FnMut(Progress<'_>),
) -> Result<Option<(Described, String)>, PartRefusal> {
    let Some(described) = described_core_text(
        judging,
        &origin,
        asked,
        overlay,
        (None, through),
        &mut *progress,
    )
    .map_err(PartRefusal::Diagnostics)?
    else {
        return Ok(None);
    };
    let source = origin
        .read(overlay)
        .map_err(|refusal| PartRefusal::Diagnostics(vec![*refusal]))?;
    let declaration = Qualifier::from(
        described
            .path
            .trim_start_matches('/')
            .split('/')
            .collect::<Vec<_>>(),
    );

    let reached = Fold::new(judging, &[], through)
        .core_text_part(
            &source,
            rung,
            |view| part_of_view(view, &declaration),
            &mut *progress,
        )
        .ok_or(PartRefusal::Unit)?;

    match reached {
        Reached::Made { read, .. } => Ok(Some((described, read))),
        Reached::Unmade(error) => Err(PartRefusal::Diagnostics(of_error(error))),
    }
}

/// The declaration at `declaration`'s part of what a part rung holds: what an ANF or a CPS module holds of its lineage, and of the emitted module the functions the CPS module it was emitted from names for it.
fn part_of_view(view: PartView<'_>, declaration: &Qualifier) -> String {
    match view {
        PartView::Anf(module) => module.part(*declaration).to_string(),
        PartView::Cps(module) => module.part(*declaration).to_string(),
        PartView::Wasm { module, from } => module
            .part_within(&emitted_names(from, declaration), MAX_LINE_WIDTH)
            .to_string(),
    }
}

/// The Wasm functions the emitter makes of what `module` holds of the declaration at `declaration`: each function of its lineages, each heap twin with what the frame bound lifted into it, and each function a continuation of it stands in.
fn emitted_names(module: &curios_cps::Module, declaration: &Qualifier) -> HashSet<FuncName> {
    held(module)
        .into_iter()
        .filter(|(lineage, _)| lineage.declaration == *declaration)
        .flat_map(|(_, held)| {
            let twins = held
                .twins
                .into_iter()
                .flat_map(|twin| iter::once(twin.function).chain(twin.lifted));
            held.functions
                .into_iter()
                .chain(twins)
                .chain(held.standing_in)
        })
        .flat_map(|function| emitted_functions(module, function))
        .collect()
}

/// The declaration's text as its author wrote it, parsed and reprinted.
fn text_part(described: &Described) -> Result<String, UnitPartRefusal> {
    let Some(declaration) = &described.declaration else {
        return Ok(String::new());
    };
    let path = Path::new(&described.path);
    let file = declaration.text.source.file().unwrap_or(path);

    Module::overlaid(file, declaration.written())
        .map(|module| module.printed(&SYNTAX).to_string())
        .map_err(|error| {
            stopped_part(vec![Diagnosis {
                severity: Severity::Error,
                report: error.report(),
            }])
        })
}

/// The items the declaration `asked` names lowered to in the subject's own lowering `own`, over the units in `scope`; refused for a unit in scope's declaration, which keeps no lowering, with the file that holds it.
fn lowered_part(
    asked: &Global,
    scope: &[&Unit],
    own: &PreparedText,
) -> Result<String, UnitPartRefusal> {
    let Some((name, lowered, unit)) = declared_where(scope, own, asked) else {
        return Ok(String::new());
    };
    if unit.is_some() {
        let file = lowered
            .anchors()
            .written(&name)
            .and_then(|(text, _)| text.source.file().map(Path::to_path_buf));

        return Err(UnitPartRefusal::Kept { file });
    }
    let part = part_of(own.core(), own.anchors(), &name);

    Ok(own
        .core()
        .spelled(&narrowed(
            dumped_over(scope.iter().map(|unit| unit.core())),
            part,
        ))
        .to_string())
}

/// The items the declaration `asked` names, in the elaborated module of the unit in `scope` that declares it, or in `elaborated`, the subject's own as elaborated, where the subject declares it: empty where neither holds it, as the subject's own does before it is handed.
fn elaborated_part(
    asked: &Global,
    scope: &[&Unit],
    own: &PreparedText,
    elaborated: Option<&Declarations>,
) -> String {
    let Some((name, lowered, unit)) = declared_where(scope, own, asked) else {
        return String::new();
    };
    let Some(declarations) = unit.map(Unit::core).or(elaborated) else {
        return String::new();
    };
    let part = part_of(lowered.core(), lowered.anchors(), &name);

    declarations
        .spelled(&narrowed(
            dumped_over(scope.iter().map(|unit| unit.core())),
            part,
        ))
        .to_string()
}

/// Every name the items of `declarations` written in the text `name` was written in declare, by `anchors`: a declaration's part of its module, a type's constructors and methods with it.
fn part_of<T: Build>(
    declarations: &Declarations<T>,
    anchors: &Anchors,
    name: &Global,
) -> BTreeSet<Global> {
    let text = anchors.text_key(name);

    declarations
        .items
        .iter()
        .map(Item::declared_names)
        .filter(|names| {
            names.contains(name)
                || names
                    .iter()
                    .any(|named| text.is_some() && anchors.text_key(named) == text)
        })
        .flatten()
        .collect()
}

/// `spelling`, writing of a module the items declaring one of `part` and no other.
fn narrowed(spelling: Rc<Spelling>, part: BTreeSet<Global>) -> Rc<Spelling> {
    Rc::new(Rc::unwrap_or_clone(spelling).narrowed_to(part))
}

/// The spelling a dump of a unit's Core is written in: Curios/Core proper, a test's form made against `before`, the elaborated modules of the units before it, the prelude's roots first.
fn dumped_over<'a>(before: impl IntoIterator<Item = &'a Declarations>) -> Rc<Spelling> {
    let scope = FormScope::over(SYNTAX, before);

    Rc::new(
        Spelling::core_text(&SYNTAX)
            .with_form_scope(Rc::new(scope))
            .written_as_text(),
    )
}
