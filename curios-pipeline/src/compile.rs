//! The stage sequence itself: [`compile_entrypoint`] and the two halves it is assembled from — the type-checking prologue and the back half — each observing every [`Stage`] it produces before moving past it.

#[cfg(test)]
pub mod test_support;

use {
    super::{DumpScope, Judging, Over, Stage},
    curios_abi::{ForeignFunction, ForeignStore, test_report},
    curios_cert::Refusal,
    curios_common::{
        About, Authored, Candidates, CompilerFault, DEFECT_LINE, Kind, Location, Qualifier, Report,
        Said, Style, recurse,
    },
    curios_core::{
        Apply, Bound, Build, Exhaustion, Field, Free, Func, Global, Intrinsic, Let, Mention,
        Places, Program, Proj, Reducer, Shaped, Subterm, Term, Traverse, Visit, foreign_type,
    },
    curios_elab::{
        Concluded, Context, ElaboratedUnit, Established, InModuleOf, Observed, ReaderWrites,
        Readers, Reading, Recompile, Recompiled, Tail, Traces, Walked, elaborate_and_zonk_entry,
        elaborate_and_zonk_program, elaborate_and_zonk_unit,
    },
    curios_emit::into_wasm,
    curios_erase::{ErasedBaseline, Erasures, certified_units, erase_program, erase_unit},
    curios_explicate::explicate_module,
    curios_lower::{
        Broken, LoweredEntry, PreparedText, UnitSource, into_core_entry, into_core_unit,
        into_core_with_prelude,
    },
    curios_surface::{
        Anchors, Arm, Compiled, Entrypoint, Islands, Lint, Lowered, Matrix, Node, ReaderPosition,
        RootSource, Spelling, Spellings, SyntaxRegistry, Transient, embed, foreign_declared,
        in_module_of, spell,
    },
    curios_tracing::profile,
    curios_unit::{
        Accepted, Alongside, Globals, Holder, Predecessors, Rechecked, Unit, certify_declarations,
        certify_program, certifying_with_helpers, elaborating_with_helpers,
    },
    std::{
        cell::{LazyCell, RefCell},
        collections::{BTreeSet, HashMap},
        fmt, io,
        rc::Rc,
        sync::Arc,
    },
};

/// What a unit's lowering decided beside its module: its lints, and the prefix of every mount some reference of it was written under — see [`Lint`]. Taken off the lowering before elaboration consumes it and credited with the binders elaboration's proofs read however elaboration ended, so a question about a program has them whether or not elaboration accepted it.
#[derive(Debug, Clone, Default)]
pub struct Findings {
    pub lints: Vec<Lint>,
    /// Where the unit's texts lie, which every lint of it stands in.
    pub anchors: Anchors,
    /// `None` where it is not known: the unit holds an item the parser could not read, or no lowering made it.
    pub reached: Option<BTreeSet<Qualifier>>,
}

impl Findings {
    /// A unit's, decided where it was made ([`Unit::lints`]): none of a unit read from Curios/Core, which no lowering made ([`Unit::text`]).
    pub fn of_unit(unit: &Unit) -> Self {
        unit.text()
            .map(|text| Self {
                lints: unit.lints().to_vec(),
                anchors: text.anchors().clone(),
                reached: text.reached().cloned(),
            })
            .unwrap_or_default()
    }

    /// A program's: its unit's, and those of the term it closes with, `closing`, decided where that term was elaborated.
    pub fn of_program(unit: &Unit, closing: Vec<Lint>) -> Self {
        let own = Self::of_unit(unit);

        Self {
            lints: Lint::ordered([own.lints, closing].concat(), &own.anchors),
            ..own
        }
    }

    /// A lowering's that made no unit, gathered now as a unit gathers its own: the lowering's lints, and the binder lints its elaboration `observed`, whatever that elaboration concluded.
    pub fn of_text(text: &PreparedText, observed: &Observed) -> Self {
        Self::gathered(
            text.lints(),
            observed,
            text.anchors().clone(),
            text.reached().cloned(),
        )
    }

    /// The lints the lowering `decided`, and the binder lints elaboration `observed`, in reading order as `anchors` place them.
    fn gathered(
        decided: &[Lint],
        observed: &Observed,
        anchors: Anchors,
        reached: Option<BTreeSet<Qualifier>>,
    ) -> Self {
        Self {
            lints: Lint::ordered(
                decided
                    .iter()
                    .chain(&observed.lints)
                    .chain(&observed.closing.lints)
                    .cloned()
                    .collect(),
                &anchors,
            ),
            anchors,
            reached,
        }
    }

    /// Each lint as a reader sees it, placed where the unit's texts lie now.
    pub fn reports(&self) -> Vec<Report> {
        self.lints
            .iter()
            .map(|lint| lint.report(&[&self.anchors]))
            .collect()
    }
}

/// What checking a program decides: the entry's findings, and the verdict — which is a `Result` of its own because a lint is not a refusal, and an entry that lowers has findings whatever elaboration then says about it.
#[derive(Debug)]
pub struct Checked {
    pub entry: Findings,
    pub verdict: Result<CheckedProgram, CompileError>,
}

/// A program the checks accepted: its declarations and the term that closes it, beside what the certifier concluded about its declarations, which a question about one of them reads its totality off.
#[derive(Debug)]
pub struct CheckedProgram {
    pub program: curios_core::Program,
    pub certification: curios_unit::Certification,
}

/// A compile failure, split for process-level reporting: a written-goal batch is *incomplete* development state, everything else a hard *failure*, and hard failures beside written goals are *mixed*. The CLI maps them to exit codes — 2 for incomplete, 1 for the other two, since a refusal is one whatever stands beside it — so tooling can distinguish "here is your goal batch" from "something is wrong" without parsing stderr.
///
/// All three carry what was said as located [`Report`]s — one per goal for a batch, one per refusal otherwise — rather than as text, so a consumer placing a diagnostic in a buffer reads the span instead of parsing the place back out of the text. The text is the reports rendered, through `Display` or the `String` conversion, and it is exactly the text the CLI prints: the located form and the printed form are one value.
#[derive(Debug)]
pub enum CompileError {
    Incomplete(Vec<Report>),
    Failure(Vec<Report>),
    /// The first `failures` reports are the hard ones and the rest the goals, each half in item order. A transport placing diagnostics reads the split off the count; a reader of the printed form gets the refusals first, since those are what stops the program compiling once the goals are filled.
    Mixed {
        reports: Vec<Report>,
        failures: usize,
    },
}

impl CompileError {
    /// Classify a front-end error by [`curios_elab::Error::is_incomplete`], member by member: incomplete when every member of a batch is, a failure when none is, mixed otherwise. `reports` locates one member.
    pub(crate) fn of(
        error: &curios_elab::Error,
        reports: impl Fn(&curios_elab::Error) -> Vec<Report>,
    ) -> Self {
        let (goals, refusals): (Vec<_>, Vec<_>) =
            error.each().partition(|member| member.is_incomplete());
        let located = |members: Vec<&curios_elab::Error>| {
            members.into_iter().flat_map(&reports).collect::<Vec<_>>()
        };

        match (refusals.is_empty(), goals.is_empty()) {
            (true, _) => Self::Incomplete(located(goals)),
            (false, true) => Self::Failure(located(refusals)),
            (false, false) => {
                let mut reports = located(refusals);
                let failures = reports.len();
                reports.extend(located(goals));
                Self::Mixed { reports, failures }
            }
        }
    }

    /// `failures` — hard ones, reported first — ahead of what this error carries; the classification follows, a goal batch behind a failure being mixed.
    pub fn after_failures(self, mut failures: Vec<Report>) -> Self {
        let count = failures.len();
        match self {
            Self::Incomplete(goals) => {
                failures.extend(goals);
                Self::Mixed {
                    reports: failures,
                    failures: count,
                }
            }
            Self::Failure(more) => {
                failures.extend(more);
                Self::Failure(failures)
            }
            Self::Mixed {
                reports,
                failures: hard,
            } => {
                failures.extend(reports);
                Self::Mixed {
                    reports: failures,
                    failures: count + hard,
                }
            }
        }
    }

    /// What was said, located, whichever way it was classified.
    pub fn reports(&self) -> &[Report] {
        match self {
            Self::Incomplete(reports) | Self::Failure(reports) | Self::Mixed { reports, .. } => {
                reports
            }
        }
    }
}

impl CompileError {
    /// What stopped the compile as a reader of `style` sees it: each report a block, a blank line between, the refusals as errors and the written goals as goals.
    pub fn rendered(&self, style: &Style) -> String {
        // The refusals lead a mixed batch, which is what its count says.
        let refused = match self {
            Self::Failure(reports) => reports.len(),
            Self::Incomplete(_) => 0,
            Self::Mixed { failures, .. } => *failures,
        };

        self.reports()
            .iter()
            .enumerate()
            .map(|(index, report)| {
                let kind = match index < refused {
                    true => Kind::Error,
                    false => Kind::Goal,
                };

                report.rendered(kind, style)
            })
            .collect::<Vec<_>>()
            .join("\n\n")
    }
}

impl fmt::Display for CompileError {
    /// [`CompileError::rendered`] for a reader standing nowhere who sees no colour.
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(&self.rendered(&Style::plain()))
    }
}

impl From<CompileError> for String {
    fn from(error: CompileError) -> Self {
        error.to_string()
    }
}

/// What a unit holding items the parser could not read compiles to: a refusal listing every broken item, ahead of whatever elaboration said of the rest — a broken item is refused as a refused item is, and the reader fixing it is owed the goals and refusals beside it in the same run. Nothing past elaboration is reached, so no unit is judged, erased or filed with a hole in it.
pub fn with_broken<T>(broken: &Broken, result: Result<T, CompileError>) -> Result<T, CompileError> {
    if broken.is_empty() {
        return result;
    }

    Err(match result {
        Ok(_) => CompileError::Failure(broken.reports()),
        Err(error) => error.after_failures(broken.reports()),
    })
}

/// Where a report about the unit lowered as `text` is placed: the unit's own declarations first, then those of the units in its scope.
pub fn anchors_of<'a>(text: &'a PreparedText, predecessors: Predecessors<'a>) -> Vec<&'a Anchors> {
    std::iter::once(text.anchors())
        .chain(predecessors.anchors())
        .collect()
}

/// What elaboration refused `declarations` with, as a compilation reports it: every member read against one set of tables, so a name is spelled and a declaration placed alike in each. `text` is the lowering the refused terms came from and `predecessors` the units it was lowered against, whose tables say how a name is written and where a declaration lies; `lexicons` are those of every unit `declarations` was read over, which is the lowering's own unit too where `declarations` is a term elaborated over it.
pub fn elaborator_refusal<T: Build + 'static>(
    error: &curios_elab::Error,
    declarations: &curios_core::Declarations<T>,
    lexicons: &[&curios_core::Lexicon],
    text: &PreparedText,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
) -> CompileError {
    refusal_read(
        error,
        declarations,
        None,
        lexicons,
        text,
        predecessors,
        syntax,
    )
}

/// [`elaborator_refusal`] of the module the lowering `text` made, read where its unit keeps what a report spells the unit's own names by and places its reader in ([`PreparedText::lexicon`], [`PreparedText::places`]): over a baseline, those of the baseline revised, so a refusal reads the declarations the edit reached.
pub fn lowering_refusal(
    error: &curios_elab::Error,
    lexicons: &[&curios_core::Lexicon],
    text: &PreparedText,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
) -> CompileError {
    let lexicon = text.lexicon();
    refusal_read(
        error,
        text.core(),
        Some((&lexicon, text.places())),
        lexicons,
        text,
        predecessors,
        syntax,
    )
}

/// What elaboration refused `declarations` with, read against `kept`, the lexicon and places its unit keeps for it, where there are any.
fn refusal_read<T: Build + 'static>(
    error: &curios_elab::Error,
    declarations: &curios_core::Declarations<T>,
    kept: Option<(&curios_core::Lexicon, &curios_core::Places)>,
    lexicons: &[&curios_core::Lexicon],
    text: &PreparedText,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
) -> CompileError {
    read_for_report(
        declarations,
        kept,
        lexicons,
        text,
        predecessors,
        syntax,
        |reading| CompileError::of(error, |member| member.reports(reading)),
    )
}

/// What erasure refused `declarations` with, as the one report each of its refusals is: in erasure's words, the program having been certified.
pub fn erasure_refusal(
    error: &curios_erase::Error,
    declarations: &curios_core::Declarations,
    lexicons: &[&curios_core::Lexicon],
    text: &PreparedText,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
) -> CompileError {
    read_for_report(
        declarations,
        None,
        lexicons,
        text,
        predecessors,
        syntax,
        |reading| CompileError::Failure(error.reports(reading.spelling(), reading.anchors)),
    )
}

/// What is answered of a unit's reader over the unit's `spellings`: what they write ([`ReaderWrites`]), by resolution in reverse ([`spell`]), and what stands in the module of a type ([`InModuleOf`]), by the paths it reads ([`in_module_of`]). The spellings are made by the first question of either, and by no elaboration that asks none.
fn reader_answers<'s>(
    spellings: impl FnOnce() -> Rc<Spellings> + 's,
) -> (ReaderWrites<'s>, InModuleOf<'s>) {
    let written = Rc::new(LazyCell::new(spellings));
    let listed = Rc::clone(&written);

    (
        Box::new(move |island, owner, declaration| {
            spell(&written, island, owner, declaration).is_some()
        }),
        Box::new(move |type_| in_module_of(&listed, type_)),
    )
}

/// A context to elaborate what the lowering `lowered` holds in, over `predecessors`: the imports its `use` lines brought into scope and what is answered of its reader ([`reader_answers`]) installed, for a unit, a recompile and a program's closing term alike.
fn context_for<'s>(
    judging: &Judging,
    syntax: &SyntaxRegistry,
    lowered: &'s PreparedText,
    predecessors: Predecessors<'s>,
) -> Context<'s> {
    let mut context = Context::new(judging.budget, *syntax);
    context.hear(judging.spelled_hearing(syntax));
    context.set_imports(lowered.imports().clone());
    let (writes, beside) = reader_answers(move || Rc::new(lowered.spellings(&predecessors.text())));
    context.set_reader(writes, beside);

    context
}

/// A unit's lowering elaborated by `walk`, in a context made for it ([`context_for`]) that also holds the names its parser could not read, and let go with it: what the context observed handed back beside what `walk` came to, whatever that is, a lint being no part of its verdict.
pub fn elaborating<'s, T>(
    judging: &Judging,
    syntax: &SyntaxRegistry,
    lowered: &'s PreparedText,
    predecessors: Predecessors<'s>,
    walk: impl FnOnce(&mut Context<'s>) -> T,
) -> (T, Observed) {
    let mut context = context_for(judging, syntax, lowered, predecessors);
    context.set_broken(lowered.broken().names(), lowered.broken().witnesses());
    let walked = walk(&mut context);

    (walked, context.observed())
}

/// `report` over the reading a refusal of `declarations` is spelled and placed by: its unit's names spelled as resolution reaches them from the reader's place, and its positions placed in the files they were written in.
fn read_for_report<T: Build + 'static>(
    declarations: &curios_core::Declarations<T>,
    kept: Option<(&curios_core::Lexicon, &curios_core::Places)>,
    lexicons: &[&curios_core::Lexicon],
    text: &PreparedText,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    report: impl FnOnce(&Reading<'_, T>) -> CompileError,
) -> CompileError {
    let spellings = Rc::new(text.spellings(&predecessors.text()));
    let reading = Reading {
        declarations,
        kept,
        scope: lexicons,
        syntax,
        spellings: Some(&spellings),
        islands: Some(text.islands()),
        minted: Some(text.minted()),
        anchors: &anchors_of(text, predecessors),
    };

    report(&reading)
}

/// How a term of `declarations`, a unit's module kept under `kept` where it keeps one, is spelled for a reader standing at its declaration `owner`: the spelling every report of the unit's terms shares ([`Reading::spelling`]), each unit of `scope` read by the lexicon it keeps, and its reader placed at the declaration. What a question about one declaration prints its type in.
pub fn spelling_at<T: Build + 'static>(
    declarations: &curios_core::Declarations<T>,
    kept: Option<(&curios_core::Lexicon, &curios_core::Places)>,
    scope: &[&curios_core::Lexicon],
    syntax: &SyntaxRegistry,
    owner: Global,
) -> Spelling {
    let reading = Reading {
        declarations,
        kept,
        scope,
        syntax,
        spellings: None,
        islands: None,
        minted: None,
        anchors: &[],
    };

    reading.spelling().for_reader(ReaderPosition {
        owner: Some(owner),
        witnesses: Rc::default(),
        locals: Rc::default(),
    })
}

/// How a term of `declarations`, a unit's module kept under `kept`, is spelled for a reader of that unit before the reader is placed ([`Spelling::for_reader`]): every name as resolution reaches it from where the reader will stand, through what `spellings` say each of the unit's names is written as and where ([`Reading::spelling`]) and the module `minted`, what the unit's lowering recorded, says each is declared in, each unit of `scope` read by the lexicon it keeps. What a question about a place prints a type in, its reader placed in the text the place stands in.
pub fn spelling_for<T: Build + 'static>(
    declarations: &curios_core::Declarations<T>,
    kept: (&curios_core::Lexicon, &curios_core::Places),
    scope: &[&curios_core::Lexicon],
    spellings: &Rc<Spellings>,
    islands: &Islands,
    syntax: &SyntaxRegistry,
) -> Spelling {
    Reading {
        declarations,
        kept: Some(kept),
        scope,
        syntax,
        spellings: Some(spellings),
        islands: Some(islands),
        minted: None,
        anchors: &[],
    }
    .spelling()
}

/// The certifier's environment for `predecessors`: every unit in scope where it stands, read by the places it keeps for its names, with the record the certifier filed with it. Nothing of a unit is copied. Which are the compiler's own is said of each, since a name of one says itself wherever a key covers it.
pub fn globals(predecessors: Predecessors<'_>) -> Globals<'_> {
    let mut globals = Globals::default();
    for unit in predecessors.units() {
        globals.mount(unit.filed());
    }
    globals.fixed(&predecessors.fixed());

    globals
}

/// Who made the terms a verdict of the certifier's refuses, which says whose the refusal is to mend.
#[derive(Debug, Clone, Copy)]
pub enum Made {
    /// The author of a text of Curios/Core, judged as it is written.
    Written,
    /// The elaborator, which accepted them.
    Elaborated,
}

/// The compile error a certifier verdict is reported as: the refusal, named for the item it is about where there is one, and placed where `anchors`, the refused unit's own and then those of the units in its scope, say its name is written. `made` is who made the unit's terms.
pub fn certifier_refusal(
    verdict: &Refusal,
    declarations: &curios_core::Declarations,
    scope: &[&curios_core::Lexicon],
    anchors: &[&Anchors],
    syntax: &SyntaxRegistry,
    made: Made,
) -> CompileError {
    reported(
        verdict,
        declarations,
        scope,
        anchors,
        syntax,
        "a unit",
        made,
    )
}

/// The compile error a certifier verdict over a program is reported as: the refusal, named for the item it is about, or for the entrypoint where it names none, and placed where `anchors`, the program's own and then those of the units in its scope, say it is written. `made` is who made the program's terms.
pub fn program_refusal(
    verdict: &Refusal,
    declarations: &curios_core::Declarations,
    lexicons: &[&curios_core::Lexicon],
    anchors: &[&Anchors],
    syntax: &SyntaxRegistry,
    made: Made,
) -> CompileError {
    reported(
        verdict,
        declarations,
        lexicons,
        anchors,
        syntax,
        "the entrypoint",
        made,
    )
}

/// The compile error `verdict` is reported as, `unnamed` naming what it is about where it names no declaration. A budget that ran out is told as every stage tells one ([`ReduceError::say_spent`](curios_core::ReduceError::say_spent)); any other is the certifier's, in its words and in Curios/Core, but for a rule it asks alone ([`asked_by_the_certifier_alone`]), which is its author's to mend and is spelled as a report is, its operators opened ahead of it ([`open_methods`]). Where the terms were [`Made::Elaborated`], which is to say accepted by the elaborator, one of the two checkers is wrong, and the report closes on where that is reported; a text of Curios/Core is its author's.
fn reported(
    verdict: &Refusal,
    declarations: &curios_core::Declarations,
    scope: &[&curios_core::Lexicon],
    anchors: &[&Anchors],
    syntax: &SyntaxRegistry,
    unnamed: &str,
    made: Made,
) -> CompileError {
    // What is its author's to mend is spelled as the elaborator's reports are, and what is said about the compiler as the certifier read it.
    let mended = matches!(made, Made::Elaborated) && asked_by_the_certifier_alone(&verdict.error);
    let spelling = match mended {
        true => Reading {
            declarations,
            kept: None,
            scope,
            syntax,
            spellings: None,
            islands: None,
            minted: None,
            anchors,
        }
        .spelling(),
        false => Spelling::for_refusal(declarations, scope, syntax),
    };

    let refused = verdict
        .named(declarations, &spelling)
        .unwrap_or_else(|| unnamed.to_string());
    let mut said = Said::default();
    match verdict.error.refusal() {
        Some(spent) => {
            said.text("budget spent");
            said.stating(format_args!("certifying: {refused}"));
            spent.say_spent(&mut said);
            said.stating("each declaration is certified on a budget of its own");
        }
        None => {
            said.text("certifier refusal");
            said.stating(format_args!("refused: {refused}"));
            for line in verdict.rendered(declarations, &spelling).lines() {
                said.stating(line);
            }
            if matches!(made, Made::Elaborated) && !mended {
                said.stating("every declaration is checked twice");
                said.stating("the two checks disagree on this one");
                said.stating(DEFECT_LINE);
            }
        }
    }

    CompileError::Failure(vec![Report::of(
        refused_at(anchors, verdict.name.as_ref()),
        said,
    )])
}

/// Whether `error` is of the one rule the elaborator does not ask, so that a program it accepted is its author's to mend: that a proof is taken at the instance its size is of ([`SizeMoved`](curios_cert::Error::SizeMoved)). Both checkers ask every other.
fn asked_by_the_certifier_alone(error: &curios_cert::Error) -> bool {
    match error {
        curios_cert::Error::SizeMoved { .. } => true,
        curios_cert::Error::AtSorts { refusal, .. } => asked_by_the_certifier_alone(refusal),
        _ => false,
    }
}

/// Open, in the two propositions of a refusal that is its author's to mend ([`asked_by_the_certifier_alone`]), each call of a witness's method ([`with_methods_opened`]), so that `n + 1` is told as `n + 1` and not as a call of the method of `Add(Nat)`'s witness.
///
/// The elaborator writes a method back as its operator before it reports, and is gone where the certifier refuses. No program writes a witness, and a term its reader cannot write is shown by what it comes to ([A diagnostic spells what its reader can write](../../documentation/design/tooling/a-diagnostic-spells-what-its-reader-can-write.md)): read by a certifier made over what the one that refused was `lent`, in no arm, so no arm's equation is read into what is told.
fn open_methods(budget: u64, lent: &dyn curios_cert::Environment, error: &mut curios_cert::Error) {
    match error {
        curios_cert::Error::SizeMoved { kept, taken, .. } => {
            let mut certifier = curios_cert::Certifier::over(budget, lent);
            for proposition in [kept, taken] {
                **proposition = with_methods_opened(&mut certifier, proposition);
            }
        }
        curios_cert::Error::AtSorts { refusal, .. } => open_methods(budget, lent, refusal),
        _ => {}
    }
}

/// `term` with each call of a witness's method in it opened ([`call_opened`]), those that what it comes to holds among them, and everything around one as it is held. One under a binder it names stands whole, no reducer holding its variable, and so does one that opens to nothing, with what it is handed.
///
/// Every call is opened before any is put in its place, so which of two that hold one another is met first decides nothing.
fn with_methods_opened(reducer: &mut impl Reducer, term: &Term) -> Term {
    let met = Rc::new(RefCell::new(Vec::new()));
    let kept = Rc::clone(&met);
    term.traverse(&mut Visit::rewriting_shared(Box::new(
        move |_, term: &Term| {
            method_called(term).map(|_| {
                if term.closed() {
                    kept.borrow_mut().push(term.clone());
                }
                term.clone()
            })
        },
    )));

    let mut opened = HashMap::new();
    for call in met.take() {
        if !opened.contains_key(&call)
            && let Some(value) = call_opened(reducer, &call)
        {
            let value = recurse(|| with_methods_opened(reducer, &value));
            opened.insert(call, value);
        }
    }
    if opened.is_empty() {
        return term.clone();
    }

    term.traverse(&mut Visit::rewriting_shared(Box::new(
        move |_, term: &Term| opened.get(term).cloned(),
    )))
}

/// What `call`, a call of a witness's method, is told as: what its witness states of the method, at what it is handed as that is held, so a function its author wrote stays called by its name and nothing is run to tell a sum. A method that takes what it is handed apart is evaluated as the certifier evaluates it, which chooses its case or leaves the call. `None` where the call stands: it comes to nothing else, or the budget is spent, and the held form is the same term, only harder to read.
fn call_opened(reducer: &mut impl Reducer, call: &Term) -> Option<Term> {
    match method_opened(reducer, call) {
        Some(value) if !matches!(&*value, Subterm::Match(_)) => Some(value),
        _ => reducer
            .reduce(call.clone())
            .ok()
            .filter(|value| value != call),
    }
}

/// `call` with its method alone reduced, and applied to what the call hands it: `None` where the method reduces to nothing else, as one of a witness that recurs does.
fn method_opened(reducer: &mut impl Reducer, call: &Term) -> Option<Term> {
    let Subterm::Apply(Apply { head, arguments }) = &**call else {
        return reducer
            .reduce(call.clone())
            .ok()
            .filter(|method| method != call);
    };
    let head = method_opened(reducer, head)?;

    Some(match &*head {
        Subterm::Func(Func { telescope }) if telescope.len() == arguments.len() => telescope.open(
            &arguments
                .iter()
                .map(|argument| &argument.term)
                .collect::<Vec<_>>(),
        ),
        _ => Subterm::Apply(Apply {
            head,
            arguments: arguments.clone(),
        })
        .into(),
    })
}

/// The method `term` is a call of, or is, where it is a witness's: what is projected off its dictionary, through as many superclasses as stand between.
fn method_called(term: &Term) -> Option<&Term> {
    let mut method = term;
    while let Subterm::Apply(Apply { head, .. }) = &**method {
        method = head;
    }
    let mut dictionary = method;
    while let Subterm::Proj(Proj {
        head,
        field: Field::Struct(..),
    }) = &**dictionary
    {
        dictionary = head;
    }
    let of_a_witness = matches!(
        dictionary.head_name(),
        Some(Mention::Declaration(Global::Witness(_)))
    );

    (matches!(&**method, Subterm::Proj(_)) && of_a_witness).then_some(method)
}

/// Where a refusal of `name` stands, as `anchors` say: where its name is written, or, for the term a program closes with, which no name stands for, where that term is.
///
/// **A kernel's refusal stands at the declaration it refuses**, as Lean's elaborator reports a kernel exception at the declaration it was adding: the certifier judges a term and names the declaration it judged, and the place is the reader's to find, by the declaration's name.
fn refused_at(anchors: &[&Anchors], name: Option<&Global>) -> Option<curios_common::Span> {
    match name {
        Some(name) => Anchors::label(anchors, name),
        None => anchors.first().and_then(|own| {
            own.texts_of(curios_core::Anchor::of(curios_core::Anchored::Entry))
                .into_iter()
                .next()
                .map(|(_, span)| span)
        }),
    }
}

/// What erasure refused a unit read from Curios/Core with, as the one report each of its refusals is: in erasure's words, placed by `anchors` alone, since no lowering's tables spell its names.
pub fn erasure_reported(
    error: &curios_erase::Error,
    declarations: &curios_core::Declarations,
    lexicons: &[&curios_core::Lexicon],
    anchors: &[&Anchors],
    syntax: &SyntaxRegistry,
) -> CompileError {
    let reading = Reading {
        declarations,
        kept: None,
        scope: lexicons,
        syntax,
        spellings: None,
        islands: None,
        minted: None,
        anchors,
    };

    CompileError::Failure(error.reports(reading.spelling(), reading.anchors))
}

/// What type-checking refused a program with: the elaborator's own error where it was the elaborator that refused, beside the refusal as a compilation reports it.
#[derive(Debug)]
pub struct Refused {
    /// The elaborator's error as it raised it. Absent where the program never reached a verdict of the elaborator's alone: it did not lower, or holds an item the parser could not read and nothing else failed.
    pub error: Option<Box<curios_elab::Error>>,
    pub reported: CompileError,
}

impl From<Box<Report>> for CompileError {
    /// A refusal that arrives as its report is the hard failure it reports.
    fn from(report: Box<Report>) -> Self {
        Self::Failure(vec![*report])
    }
}

impl fmt::Display for Refused {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.reported.fmt(formatter)
    }
}

/// One refusal the certifier reached over a program put whole: its verdict, and the reports a compilation makes of it, placed where the refused declaration is written.
#[derive(Debug)]
pub struct Refuted {
    pub verdict: Refusal,
    pub reported: Vec<Report>,
}

/// Put `entry` to what `tail` judges an authored entry at: the program contract, with what closes the program executed ([`executed`]), or the empty proposition where it is put as a proof. A test program's entry is left as it stands: its tail is the elaborator's to synthesize and to state the type of.
fn state(entry: &mut curios_core::Entrypoint<Lowered>, tail: &EntryTail, syntax: &SyntaxRegistry) {
    match tail {
        EntryTail::Program => {
            entry.body = executed(&entry.body, syntax);
            entry.type_ = Some(Lowered::intrinsic(Intrinsic::IoType(
                Lowered::tuple_type_unit(),
            )));
        }
        EntryTail::False => {
            let empty = Global::Authored(syntax.proof.false_type.authored());

            entry.type_ = Some(Lowered::written(empty));
        }
        EntryTail::Test { .. } => {}
    }
}

/// `term` with each of its tails handed to `/std/Program`'s `execute`, which says what a value of the tail's type does as a whole program: the tail's type is the call's implicit, read by inference, and its witness is resolved as an operator's is.
///
/// A tail is reached through a block of local definitions to what the block closes with, through a `!` to what its continuation closes with, and through a `match` to each of its arms. Anything else is one. A written goal is left as it stands, so it is asked at the entry's own type.
///
/// The whole term is not what is executed: a `!` reads its region from the type it is checked against, and a term handed to `execute` is checked against that call's unsolved implicit. With the tails executed, the entry's stated type is every region's on the way to them, as it is where nothing is executed.
///
/// The call binds nothing, so no scope is opened: each body is rewritten where it lies.
fn executed(term: &Lowered, syntax: &SyntaxRegistry) -> Lowered {
    let rebuilt = recurse(|| match &**term {
        Node::Core(Subterm::Let(block)) => Lowered::from(Subterm::Let(Let::new(
            block.bindings().to_vec(),
            block.tail().map_body(|tail| executed(tail, syntax)),
        ))),
        Node::Transient(Transient::Bang(bang)) => {
            Lowered::bang(bang.action.clone(), closing(&bang.continuation, syntax))
        }
        Node::Transient(Transient::Matrix(matrix)) => Lowered::matrix(Matrix {
            head: matrix.head.clone(),
            arms: matrix
                .arms
                .iter()
                .map(|arm| Arm {
                    alternatives: arm
                        .alternatives
                        .iter()
                        // A guard answers whether its arm is taken, never a tail.
                        .map(|row| row.map_body(|body| executed(body, syntax)))
                        .collect(),
                })
                .collect(),
        }),
        Node::Transient(Transient::Goal(_)) => term.clone(),
        _ => {
            let execute = Lowered::registered_method(syntax.program.execute);

            Lowered::apply(execute, vec![term.clone()])
        }
    });

    match term.extent() {
        Some(extent) => Lowered::placed(extent, rebuilt),
        None => rebuilt,
    }
}

/// A `!`'s continuation, a function over the binder written before it, with the tails of what it answers executed.
fn closing(function: &Lowered, syntax: &SyntaxRegistry) -> Lowered {
    let Node::Core(Subterm::Func(func)) = &**function else {
        panic!("a continuation is lowered as a function literal");
    };
    let rebuilt = Lowered::from(Subterm::Func(Func {
        telescope: func.telescope.map_terminal(|body| executed(body, syntax)),
    }));

    match function.extent() {
        Some(extent) => Lowered::placed(extent, rebuilt),
        None => rebuilt,
    }
}

/// Why a program's elaborated entry is present wherever it is read: elaboration withholds an entry, recording no refusal, only when it reaches an item the lowering could not read, and `with_broken` turns any such item into a failure first.
const WITHHELD_ONLY_WHEN_BROKEN: &str = "an entry is withheld only for reaching an item that did not parse, which fails the compile first";

/// Which final term a compilation checks, and what it is judged at: the one the author wrote, as a program or at `False`, or the test tail synthesized from a unit's registered tests. A policy rather than a boolean at each call site, so the program shapes a unit can compile to are named where they diverge — and the whole of what an entry can be judged at, since nothing else states its type.
#[derive(Clone)]
pub enum EntryTail {
    /// The authored entrypoint as a program: judged at `Io({})`, each of its tails run through `/std/Program`.
    Program,
    /// The authored entrypoint as an alleged proof of the empty proposition, judged at `/std/Bool/False`: how `wonder --false` and the soundness board put a subject through [`examine_entrypoint`].
    False,
    /// `runner` over the tests in scope at or under any of `under`, a whole segment at a time, replacing an executable's authored tail, or a library's absence of one, where the entry is an empty program. Only the unit compiled tested holds tests ([`curios_surface::RootSource::tested`]), so they are that unit's, wherever it stands in the fold. A tail selecting none is the runner over no test, and is built no further than its verdict.
    ///
    /// **Which tests is the program's, never the unit's.** The unit holds every test it declares whatever is selected, so one tested unit serves every selection, `wonder` and `check`; what the tail does not reach is linked into nothing, so a selection narrows the program's back end, where most of a test program's cost is.
    ///
    /// **The runner declares nothing.** It is a term, in no unit's scope and under no prefix, so no name written in a test compilation reaches it and every name that resolves there resolves in a build.
    Test {
        under: Vec<Qualifier>,
        runner: Box<Runner>,
    },
}

/// The runner's half of a test program, lowered by itself over the prelude's roots: a term that takes the tests and answers a function of the call the test run answers, which is handed it where the program is erased ([`erase_program`]).
#[derive(Clone)]
pub struct Runner {
    /// The text the term was lowered from, which a report of the tail is spelled and placed by, whatever program it closes.
    text: PreparedText,
    /// The term, and beside it the type it answers over the tests, read off `row`.
    run: curios_core::Entrypoint<Lowered>,
    row: Arc<ForeignFunction>,
}

impl Runner {
    /// The runner `source` closes with, lowered over `roots`, the prelude's, and held to [`test_report`], the row it reports through.
    pub fn of(
        roots: Predecessors<'_>,
        syntax: &SyntaxRegistry,
        source: &UnitSource<'_>,
    ) -> Result<Self, CompileError> {
        let (text, mut run) = lower_program(roots, syntax, source, None)?;
        assert!(
            text.core().items.is_empty(),
            "the runner is one term: a declaration of its text is linked by nothing"
        );
        let row = Arc::new(test_report());
        run.type_ = Some(performed_over(&row, syntax));

        Ok(Self { text, run, row })
    }
}

/// The type of a program that takes a call of `row`: a function of what a call of the row is, at the type a declaration of it would have, to the program contract.
fn performed_over(row: &ForeignFunction, syntax: &SyntaxRegistry) -> Lowered {
    let mut minted = 0;
    let mut binder = |hint: Option<&str>| {
        minted += 1;
        Free::local(minted, hint)
    };
    let call = foreign_type(&foreign_declared(
        row.signature(),
        syntax,
        || unreachable!("a call a program is handed returns"),
        Term::clone,
        &mut binder,
    ));

    embed(&Term::func_type(
        [(binder(None), call)],
        Term::intrinsic(Intrinsic::io_type(Term::tuple_type_unit())),
    ))
}

impl EntryTail {
    /// The runner a test program's tail is, where the tail is one.
    fn runner(&self) -> Option<&Runner> {
        match self {
            EntryTail::Program | EntryTail::False => None,
            EntryTail::Test { runner, .. } => Some(runner),
        }
    }

    /// The tests in scope, module by module, those the tail selects scheduled and the rest skipped: the tests `own`, the entry's unit, and `scope` hold, each a lowered module, in the fold's order and each unit's [module order](in_module_order); a program and an entry at `False` schedule none and skip none.
    ///
    /// A test program's tail is synthesized by the elaborator, in Core, once the unit's items are defined — it schedules those definitions and chooses each test's discharge from their elaborated form, so it cannot exist before them. What is decided here is *which* tests it schedules, and in what order. The records for the runner are read off the same lowered definitions the tail schedules, so the two cannot disagree about what the tests are.
    fn schedule(
        &self,
        own: &curios_core::Declarations<Lowered>,
        scope: &[&curios_core::Declarations<Lowered>],
    ) -> Vec<ScheduledModule> {
        let EntryTail::Test { under, .. } = self else {
            return Vec::new();
        };
        let selected = |test: &Global| under.iter().any(|prefix| selects(prefix, test));

        scope
            .iter()
            .copied()
            .chain([own])
            .flat_map(|declarations| {
                in_module_order(declarations.tests())
                    .into_iter()
                    .map(|(path, tests)| {
                        let (scheduled, skipped): (Vec<_>, Vec<_>) =
                            tests.into_iter().partition(|test| selected(test));

                        ScheduledModule {
                            path,
                            scheduled,
                            skipped: skipped
                                .iter()
                                .filter_map(|test| test.authored().copied())
                                .collect(),
                        }
                    })
            })
            .collect()
    }

    /// Each prefix the tail selects tests at or under that selects none of `schedule`'s: what a run names where no subject's tail selects anything at it. None for a program or an entry at `False`.
    fn unmatched(&self, schedule: &[ScheduledModule]) -> Vec<Qualifier> {
        let EntryTail::Test { under, .. } = self else {
            return Vec::new();
        };

        under
            .iter()
            .filter(|prefix| {
                !schedule
                    .iter()
                    .flat_map(|module| &module.scheduled)
                    .any(|test| selects(prefix, test))
            })
            .copied()
            .collect()
    }

    /// What the elaborator closes the program with: the authored `entry`, or the test tail over `scheduled`, which the elaborator synthesizes and states the type of.
    fn closing<'t>(
        &'t self,
        entry: &'t curios_core::Entrypoint<Lowered>,
        scheduled: &'t [Global],
    ) -> Tail<'t> {
        match self {
            EntryTail::Program | EntryTail::False => Tail::Entry(entry),
            EntryTail::Test { runner, .. } => Tail::Tests {
                runner: &runner.run,
                scheduled,
            },
        }
    }
}

/// One module's tests, as a test program's runner reports them: the module they stand in, the path of each the tail schedules, in the order it runs them, and of each it leaves out.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TestModule {
    pub path: Qualifier,
    pub scheduled: Vec<ScheduledTest>,
    pub skipped: Vec<Authored>,
}

/// One test a test program runs: its path, and where its name is written, which its runner says of a test that did not pass. `None` where no label of the name was kept.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ScheduledTest {
    pub path: Authored,
    pub location: Option<Location>,
}

/// Whether `prefix`, a path somebody wrote, selects `test`: a whole segment at a time, the test it names and every test of a module at or under it. The one statement of what a test tail's prefixes select, for what it schedules and for the prefixes that select nothing.
fn selects(prefix: &Qualifier, test: &Global) -> bool {
    test.authored()
        .is_some_and(|name| name.opens() == *prefix || name.scope().is_within(prefix))
}

/// One module's tests as [`EntryTail::schedule`] decides them.
struct ScheduledModule {
    path: Qualifier,
    scheduled: Vec<Global>,
    skipped: Vec<Authored>,
}

/// The tests a schedule's tail runs, in the order it runs them: each module's scheduled tests, a module after the other.
fn tail_tests(schedule: &[ScheduledModule]) -> Vec<Global> {
    schedule
        .iter()
        .flat_map(|module| module.scheduled.iter().copied())
        .collect()
}

/// `tests` by the module each stands in: the modules in the order their first tests come, and each module's tests in the order they come. The order a test program schedules a unit's tests in and `wonder --tests` lists them in, so a module's tests run and report together however its declarations interleave with another's.
fn in_module_order(tests: Vec<Global>) -> Vec<(Qualifier, Vec<Global>)> {
    let mut modules: Vec<(Qualifier, Vec<Global>)> = Vec::new();
    for (path, test) in tests
        .into_iter()
        .filter_map(|test| Some((test.authored()?.scope(), test)))
    {
        match modules.iter_mut().find(|(module, _)| *module == path) {
            Some((_, held)) => held.push(test),
            None => modules.push((path, vec![test])),
        }
    }

    modules
}

/// The paths of a lowered module's tests, in the order a test program schedules them — how `wonder --tests` lists them, grouped by module as the schedule groups them, so the list cannot disagree with it.
pub fn declared_test_paths<T: Build>(declarations: &curios_core::Declarations<T>) -> Vec<String> {
    in_module_order(declarations.tests())
        .into_iter()
        .flat_map(|(_, tests)| tests)
        .map(|test| test.path())
        .collect()
}

/// The report metadata of each module's tests: the path of each scheduled one, with where `anchors` place its name, and of each left out. `anchors` are asked for by the first scheduled test, and never where none is.
fn test_modules<'a>(
    schedule: Vec<ScheduledModule>,
    anchors: impl FnOnce() -> Vec<&'a Anchors>,
) -> Vec<TestModule> {
    let anchors = LazyCell::new(anchors);

    schedule
        .into_iter()
        .map(|module| TestModule {
            path: module.path,
            scheduled: module
                .scheduled
                .iter()
                .filter_map(|test| {
                    Some(ScheduledTest {
                        path: *test.authored()?,
                        location: Anchors::label(&anchors, test).map(|span| span.location()),
                    })
                })
                .collect(),
            skipped: module.skipped,
        })
        .collect()
}

/// The lowering half of the prologue: the surface tree to a core module, observed as the `text` rung.
pub fn lower_entry(
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    entrypoint: &Entrypoint,
    loader: &RootSource,
    observe: &mut dyn FnMut(Stage<'_>),
) -> Result<LoweredEntry, CompileError> {
    observe(Stage::Text(entrypoint));

    let text = predecessors.text();
    into_core_with_prelude(entrypoint, loader, &text, syntax)
        .map_err(|unlowered| CompileError::Failure(unlowered.reports()))
}

/// The elaborating half of the prologue, over an entry already lowered: the lowering's findings, credited with what elaboration's proofs read whatever its verdict, beside that verdict.
fn elaborate_lowered(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    mut lowered: LoweredEntry,
    tail: EntryTail,
    observe: &mut dyn FnMut(Stage<'_>),
) -> (Findings, Result<Program, Refused>) {
    profile!("elaborate_lowered");

    // Taken before the entry elaborates, which consumes its lowering, and gathered once it has, when every proof it writes is written and every binder lint decided.
    let decided = std::mem::take(&mut lowered.lints);
    let (anchors, reached) = (lowered.anchors.clone(), lowered.reached.take());
    let established = Established::placed(&predecessors.placed());
    let mut context = Context::new(judging.budget, *syntax);
    context.hear(judging.spelled_hearing(syntax));
    let verdict = elaborate_entry(
        &mut context,
        &established,
        predecessors,
        lowered,
        tail,
        observe,
    );
    let findings = Findings::gathered(&decided, &context.observed(), anchors, reached);
    (findings, verdict)
}

/// The elaboration of a program put whole, its declarations and the term that closes it as one module, in `context`, which the caller reads its credits and its consumption from however this ends. What puts a program whole hands the same program to the certifier (`typecheck_entrypoint`, [`examine_entrypoint`]), where a compilation takes a program's declarations as the unit they are (`enter`). What the entry is judged at is stated once for both (`state`).
///
/// `predecessors` are the units in scope, read where a report is made: where each one's declarations lie, which a report placed in one of them is resolved against, after the entry's own, the paths each gives its names, and the lexicon each keeps, which a report spells a name by.
pub fn elaborate_entry<'s>(
    context: &mut Context<'s>,
    established: &'s Established<'_>,
    predecessors: Predecessors<'s>,
    lowered: LoweredEntry,
    tail: EntryTail,
    observe: &mut dyn FnMut(Stage<'_>),
) -> Result<Program, Refused> {
    let scope = predecessors.text();
    // The registry the context was made with, which is the one its elaboration synthesizes names from.
    let syntax = &context.syntax();
    // Read by the first report, each unit's where the unit keeps it, and by no elaboration that reports nothing.
    let lexicons = LazyCell::new(|| predecessors.lexicons());
    let LoweredEntry {
        program: mut lowered,
        minted,
        names,
        lints: _,
        reached: _,
        broken,
        anchors: own,
    } = lowered;
    // Read by the first report placed in a declaration: an elaboration that reports nothing restores where no unit's declarations lie.
    let anchors = LazyCell::new(|| {
        std::iter::once(&own)
            .chain(scope.iter().map(|text| text.anchors()))
            .collect::<Vec<_>>()
    });
    // Gathered by the first report that places its reader, as an accepted unit's are where it is made.
    let islands = LazyCell::new(|| minted.islands());
    // Made by the first report that spells a name or asks what its reader writes, and by no elaboration that reports nothing. Shared with the context, which holds the question past this call.
    let names = Rc::new(names);
    let spellings = Rc::new(LazyCell::new({
        let (names, scope) = (Rc::clone(&names), scope.clone());
        move || Rc::new(names.spellings(&scope))
    }));

    let scheduled =
        tail_tests(&tail.schedule(&lowered.declarations, &lowered_before(predecessors)));

    let dumped = DumpScope {
        syntax,
        predecessors,
    };
    observe(Stage::Core(&lowered, dumped));

    // The entrypoint contract, stated in the entry: a program *is* a description of doing something and yielding nothing, so an authored entry states `Io({})`, and elaboration checks the body against it, the certifier rechecks it and erasure seals at it — each reading it off the entry. An entry put as a proof states the empty proposition instead, and those two are the whole choice: the surface entry carries no type, so no caller states another. A test program's tail replaces the written entry, and the elaborator that synthesizes it states its type.
    //
    // `Io({})` is closed, which is what lets it be stated before elaboration at all. `Io(?T)` would need a metavariable minted before the elaboration context exists, which would leave the contract a post-hoc head test on the inferred type. What closes a program is of any type `/std/Program` executes, and that costs the contract nothing: the dispatch is a call inside the entry, at each of its tails, and the call answers `Io({})`.
    state(&mut lowered.entrypoint, &tail, syntax);
    let elab_tail = tail.closing(&lowered.entrypoint, &scheduled);

    context.set_imports(names.imports().clone());
    context.set_broken(broken.names(), broken.witnesses());
    let (writes, beside) = reader_answers({
        let spellings = Rc::clone(&spellings);
        move || Rc::clone(&**spellings)
    });
    context.set_reader(writes, beside);
    let elaborated = elaborate_and_zonk_entry(
        context,
        established,
        None,
        &lowered.declarations,
        names.mounts(),
        &minted,
        elab_tail,
    );
    // What a report of this program is read against, each table made by the first report that reads one.
    let reading = || Reading {
        declarations: &lowered.declarations,
        kept: None,
        scope: &lexicons,
        syntax,
        spellings: Some(&**spellings),
        islands: Some(&*islands),
        minted: Some(&minted),
        anchors: &anchors,
    };
    // The error is kept as raised beside what it renders to: rendering is where its variant is lost.
    let (error, elaborated) = match elaborated {
        Ok(built) => (None, Ok(built)),
        Err(error) => {
            let reported = CompileError::of(&error, |member| member.reports(&reading()));

            (Some(Box::new(error)), Err(reported))
        }
    };
    let (ElaboratedUnit { declarations, .. }, entry) =
        with_broken(&broken, elaborated).map_err(|reported| Refused { error, reported })?;

    let program = Program {
        declarations,
        entrypoint: entry.expect(WITHHELD_ONLY_WHEN_BROKEN),
    };

    observe(Stage::CoreElab(&program, dumped));

    Ok(program)
}

/// Everything [`compile_entrypoint`] decides *about* a program before it builds anything from it: lowered, elaborated, zonked, judged by the certifier, and **erased**, with a refusal from any of them reported as the compile path reports it. What a question about a program's correctness is answered by.
///
/// **Erasure is a verdict, which is why the line is drawn under it rather than under the certifier.** It narrows every numeral into the erased carriers and refuses one that does not fit, and it hands the module to the erased representation's verifier, which rejects a value that evaluates itself, a mutual value group no forcing order satisfies among them. Stopping at the certifier would let `wonder` report a clean program that `run` then refuses, which is the one thing that query may not do. Below here nothing decides: `emit_from_anf` — private, so named here rather than linked — returns no `Result` at all.
///
/// The erased module is discarded. Producing it is the whole cost, and the caller wants the Core module. The program's lowering is told as soon as it is made, where `told` holds a [`ReadLowering`].
pub fn check_entrypoint(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    source: &UnitSource<'_>,
    cache: Option<&dyn Cache>,
    tail: EntryTail,
    told: Told<'_>,
) -> Result<Checked, CompileError> {
    let (entry, entered) = enter(judging, predecessors, syntax, source, cache, tail, told)?;
    let verdict = entered.and_then(|mut entered| {
        if let Some(erased) = entered.erased.take() {
            erased?;
        }
        Ok(CheckedProgram {
            program: entered.program(),
            certification: entered.unit.certification().clone(),
        })
    });

    Ok(Checked { entry, verdict })
}

/// A module of nothing, mounted nowhere: what a program's final term is elaborated, judged and erased beside where its declarations are a unit in scope.
fn nothing<T: Shaped>() -> curios_core::Declarations<T> {
    curios_core::Declarations {
        items: Vec::new().into(),
    }
}

/// The lowered module of each of `predecessors` written as a program: the items its sources declare, in the order they declare them, which is the order a test program runs its tests in.
fn lowered_before<'a>(
    predecessors: Predecessors<'a>,
) -> Vec<&'a curios_core::Declarations<Lowered>> {
    predecessors
        .text()
        .into_iter()
        .map(PreparedText::core)
        .collect()
}

/// What compiling a unit as a program's declarations adds to compiling it as any unit: the term that closes the program, elaborated in the unit's walk, and what is told of the unit on the way.
pub struct Closing<'a> {
    pub tail: Tail<'a>,
    /// Told the unit's module and the entry as they elaborated, before anything judges them.
    pub elaborated: &'a mut dyn FnMut(&curios_core::Declarations, &curios_core::Entrypoint),
}

/// Told a unit's lowering, with the binder lints its elaboration held, where the unit is refused: what a question reads the unit's findings off whatever the verdict, a program's or a library's ([`Findings::of_text`]).
pub type OnRefusal<'a> = &'a mut dyn FnMut(&PreparedText, &Observed);

/// Told how far a unit's walk over its declarations has come as it elaborates ([`Walked`]): what a caller reporting a check as it runs installs.
pub type OnWalk<'a> = &'a mut dyn FnMut(Walked<'_>);

/// What a unit's compile tells its caller as it goes, beside what it hands back: how far its walk has come ([`OnWalk`]), and its lowering with what its elaboration held where it is refused ([`OnRefusal`]). Each where the caller listens.
#[derive(Default)]
pub struct Telling<'a> {
    pub walked: Option<OnWalk<'a>>,
    pub refused: Option<OnRefusal<'a>>,
}

/// `context` listened to by `walked`, where a caller listens: the context [`elaborating`] hands its walk. The listener outlives the context and no more is asked of it: a context lives inside the borrows of what it elaborates, which the caller's listener outlasts.
pub fn listened<'s, 'w: 's>(context: &mut Context<'s>, walked: Option<OnWalk<'w>>) {
    if let Some(listener) = walked {
        context.listen(Box::new(listener));
    }
}

/// What erasing an entered program came to: the module it links to, or what erasing it refused it for.
type Erasure = Result<curios_anf::Module, CompileError>;

/// A program entered: the unit its declarations are, and the term it closes with, elaborated, accepted by the certifier and erased through the environment that accepted it ([`Entered::erased`]): what the back half needs of the entry.
///
/// **A program's declarations are a unit, and its final term is compiled over it.** The declarations are kept between compilations as any unit's are — handed back by a cache where nothing they were compiled from moved, compiled over a baseline where something did — and the term is elaborated, judged and erased on every compile: it is no declaration, and has no name to be kept under.
struct Entered {
    /// The unit of the program's declarations: restored, compiled over a baseline, or compiled whole.
    unit: Unit,
    /// The term the program closes with beside a module of nothing, as the certifier accepted it, stating the type it was judged at.
    program: Accepted<Program>,
    /// The program erased and linked through the certifier that judged it, or what erasing it refused it for: every program but a test program that schedules no test, which nothing is compiled of. The erase step both the check and the compile path take, so neither can hold a verdict the other does not.
    erased: Option<Erasure>,
    /// Every test in scope, module by module, scheduled or skipped, when the entry is compiled as a test program ([`EntryTail::schedule`]).
    modules: Vec<TestModule>,
    /// Each prefix of the test tail's that selects no test ([`EntryTail::unmatched`]).
    unmatched: Vec<Qualifier>,
}

impl Entered {
    /// The program as one module and its entry: the unit's declarations, and the term that closes it.
    fn program(&self) -> Program {
        Program {
            declarations: self.unit.core().clone(),
            entrypoint: self.program.as_program().entrypoint.clone(),
        }
    }
}

/// Enter the program `source` is: its declarations as the unit they are — the one `cache` hands back, compiled over the baseline it offers, or compiled whole and handed to it — and the term `tail` closes it with, elaborated, put to the certifier over that unit and erased through that certifier ([`judged`]). Beside it come the lowering's findings, credited by elaboration, whatever the verdict; the outer refusal is a program that did not lower.
///
/// **Where the unit is compiled the term is elaborated in its walk**, so a program holding a refused declaration reports every refusal and what its final term said beside them, as one batch. Where the unit is restored nothing of it is elaborated, and the term is elaborated alone, over the units in scope and the one restored.
fn enter(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    source: &UnitSource<'_>,
    cache: Option<&dyn Cache>,
    tail: EntryTail,
    told: Told<'_>,
) -> Result<(Findings, Result<Entered, CompileError>), CompileError> {
    let Told {
        observe,
        read,
        elaborated: told_elaborated,
        progress,
    } = told;
    let entrypoint = source
        .entrypoint()
        .expect("a program is entered from the source that carries its entrypoint");
    observe(Stage::Text(entrypoint));

    let (hit, baseline) = held(source, None, cache);
    // Announced here, where it is first known whether the declarations are held, which is what the announcement says.
    progress(Progress::Entry {
        held: hit.is_some(),
    });
    // A hit was compiled after the units in scope, which is what made it one; a baseline after the ones its offer names.
    let earlier = hit
        .as_ref()
        .map(|unit| (unit, true))
        .or(baseline.as_ref().map(|earlier| {
            let settled = predecessors
                .units()
                .iter()
                .all(|unit| !earlier.after.moved(unit));

            (&earlier.unit, settled)
        }));
    let (lowered, mut written) = lower_program(predecessors, syntax, source, earlier)?;
    if let Some(read) = read {
        read(predecessors.units(), &lowered, Some(&written));
    }

    let schedule = tail.schedule(lowered.core(), &lowered_before(predecessors));
    let scheduled = tail_tests(&schedule);
    let unmatched = tail.unmatched(&schedule);
    // Gathered where a scheduled test is placed: a program that schedules none restores where no unit's declarations lie.
    let modules = test_modules(schedule, || anchors_of(&lowered, predecessors));

    // The entrypoint contract, stated in the entry: a program *is* a description of doing something and yielding nothing, so an authored entry states `Io({})`, and elaboration checks the body against it, the certifier rechecks it and erasure seals at it — each reading it off the entry.
    state(&mut written, &tail, syntax);
    let dumped = DumpScope {
        syntax,
        predecessors,
    };
    observe(Stage::Core(
        &Program {
            declarations: lowered.core().clone(),
            entrypoint: written.clone(),
        },
        dumped,
    ));
    let closing = tail.closing(&written, &scheduled);
    // A test tail is a text of its own, spelled and placed by its own lowering, so it is closed apart from the declarations' walk, over the unit the walk made, as it is over a unit the cache handed back: the tail raises nothing of its own, so the batch of what the walk refused loses nothing by it.
    let runner = tail.runner();

    let mut findings = None;
    let closed = match (hit, baseline) {
        (Some(unit), _) => {
            let (concluded, closed) = close_over(
                judging,
                (predecessors, &unit),
                syntax,
                (&lowered, runner),
                closing,
            );
            // Told over the text lowered here, the one `read` was handed, and not over the unit's own: a place is matched to a text by the text's one allocation, and the unit's was read where the unit was made.
            if let Some(tell) = told_elaborated {
                tell(
                    predecessors.units(),
                    &lowered,
                    unit.core(),
                    unit.traces(),
                    &concluded,
                    Some(unit.certification()),
                );
            }
            // The unit's were decided where it was made, and the closing term's are decided here, where it is elaborated.
            findings = Some(Findings::of_program(&unit, concluded.lints));

            closed.map(|entry| (unit, Some(lowered), entry))
        }
        (None, earlier) => {
            let mut elaborated =
                |declarations: &curios_core::Declarations, entry: &curios_core::Entrypoint| {
                    observe(Stage::CoreElab(
                        &Program {
                            declarations: declarations.clone(),
                            entrypoint: entry.clone(),
                        },
                        dumped,
                    ));
                };
            let mut refused = |lowered: &PreparedText, observed: &Observed| {
                findings = Some(Findings::of_text(lowered, observed));
                if let (Some(tell), Some((elaborated, traces))) =
                    (told_elaborated, &observed.elaborated)
                {
                    tell(
                        predecessors.units(),
                        lowered,
                        elaborated,
                        traces,
                        &observed.closing,
                        None,
                    );
                }
            };
            let walked_closing = match runner {
                Some(_) => None,
                None => Some(Closing {
                    tail: closing,
                    elaborated: &mut elaborated,
                }),
            };
            // The program's own declarations are told of by the empty prefix the entry owns.
            let mut walked = |walked: Walked<'_>| {
                progress(Progress::Walked {
                    unit: &Qualifier::empty(),
                    done: walked.done,
                    of: walked.of,
                    on: walked.on,
                });
            };
            let moved = earlier.as_ref().map(|earlier| {
                predecessors
                    .units()
                    .iter()
                    .map(|unit| earlier.after.moved(unit))
                    .collect::<Vec<_>>()
            });
            let compiled = compile_lowered(
                judging,
                predecessors,
                syntax,
                lowered,
                earlier
                    .as_ref()
                    .zip(moved.as_deref())
                    .map(|(earlier, moved)| Over {
                        baseline: &earlier.unit,
                        moved,
                        candidates: earlier.candidates.as_deref(),
                    }),
                walked_closing,
                Telling {
                    walked: Some(&mut walked),
                    refused: Some(&mut refused),
                },
            );

            compiled.and_then(|(unit, closed)| {
                let (entry, concluded) = match closed {
                    Some(Closed { entry, concluded }) => (Some(entry), concluded),
                    // The walk closed no term: a test tail is closed apart from it, below.
                    None => (None, Concluded::default()),
                };
                if let (Some(tell), Some(text)) = (told_elaborated, unit.text()) {
                    tell(
                        predecessors.units(),
                        text,
                        unit.core(),
                        unit.traces(),
                        &concluded,
                        Some(unit.certification()),
                    );
                }

                let entry = match runner {
                    None => {
                        findings = Some(Findings::of_program(&unit, concluded.lints));
                        entry.expect(WITHHELD_ONLY_WHEN_BROKEN)
                    }
                    Some(_) => {
                        let (_, closed) = close_over(
                            judging,
                            (predecessors, &unit),
                            syntax,
                            (
                                unit.text().expect(
                                    "a program's declarations are a unit written as a program",
                                ),
                                runner,
                            ),
                            closing,
                        );
                        match closed {
                            Ok(entry) => entry,
                            Err(refused) => {
                                file_refused(source, &unit, cache);
                                return Err(refused);
                            }
                        }
                    }
                };

                Ok((unit, None, entry))
            })
        }
    };

    Ok(match closed {
        Err(error) => (findings.unwrap_or_default(), Err(error)),
        Ok((unit, lowered, entry)) => {
            // Read off the unit before the term that closes the program is judged: a lint is no part of that verdict either.
            let findings = findings.unwrap_or_else(|| Findings::of_unit(&unit));
            // The term was elaborated apart from the declarations' walk where the unit was restored or the term is a test tail, and is told of here; elaborated in the walk, it was told of there.
            if lowered.is_some() || runner.is_some() {
                observe(Stage::CoreElab(
                    &Program {
                        declarations: unit.core().clone(),
                        entrypoint: entry.clone(),
                    },
                    dumped,
                ));
            }
            let erases = match runner {
                None => Erases::Program,
                // A test program that schedules no test is compiled to nothing, so it is not erased.
                Some(_) if scheduled.is_empty() => Erases::Nothing,
                Some(runner) => Erases::Handed(&runner.row),
            };
            let judged = {
                let units = predecessors
                    .units()
                    .iter()
                    .copied()
                    .chain([&unit])
                    .collect::<Vec<_>>();
                let scope = Predecessors::over(&units);
                let text = lowered
                    .as_ref()
                    .or(unit.text())
                    .expect("a program's declarations are a unit written as a program");
                let (text, before) = closing_text((text, runner), scope, predecessors);

                judged(
                    judging,
                    (scope, before),
                    syntax,
                    entry,
                    (Placing::Lowered(text), erases),
                )
            };
            // One a cache handed back is filed already.
            if lowered.is_none()
                && let Some(cache) = cache
            {
                match &judged {
                    Err(_) | Ok((_, Some(Err(_)))) => file_refused(source, &unit, Some(cache)),
                    Ok((_, None | Some(Ok(_)))) => {
                        file(source, (&Qualifier::empty(), &unit), cache, progress);
                    }
                }
            }

            (
                findings,
                judged.map(|(program, erased)| Entered {
                    unit,
                    program,
                    erased,
                    modules,
                    unmatched,
                }),
            )
        }
    })
}

/// Hand `unit`, just compiled and named `of`, to `cache`, telling of it as it begins and as it ends.
fn file(
    source: &UnitSource<'_>,
    (of, unit): (&Qualifier, &Unit),
    cache: &dyn Cache,
    progress: &mut dyn FnMut(Progress<'_>),
) {
    progress(Progress::Filing { unit: of });
    let took = profile!("cache::put" => cache.put(source, unit));
    progress(Progress::Filed { unit: of, took });
}

/// Hand `cache` the declarations of a program whose closing term is refused: they are judged and erased, whatever is said of that term, so the next compile takes them. What the cache did not take of them is told nowhere, since the program's own refusal is what its check ends on, and the compile that accepts it files them and says so.
fn file_refused(source: &UnitSource<'_>, unit: &Unit, cache: Option<&dyn Cache>) {
    if let Some(cache) = cache {
        let _ = profile!("cache::put" => cache.put(source, unit));
    }
}

/// The term a program closes with as its declarations' walk elaborated it, with what elaboration concluded of it there.
pub struct Closed {
    pub entry: curios_core::Entrypoint,
    pub concluded: Concluded,
}

/// The lowering the term a program closes with came from, which a report of it is spelled and placed by, and the units before that lowering, of `scope`, the units before the program and the unit of its declarations last: `lowered`, the program's own, over `predecessors`, for the term it wrote, and for a test tail the runner's, over all of `scope`, whose tests it lists.
fn closing_text<'a>(
    (lowered, runner): (&'a PreparedText, Option<&'a Runner>),
    scope: Predecessors<'a>,
    predecessors: Predecessors<'a>,
) -> (&'a PreparedText, Predecessors<'a>) {
    match runner {
        Some(runner) => (&runner.text, scope),
        None => (lowered, predecessors),
    }
}

/// The term a program closes with, elaborated alone over `predecessors` and `unit`, the unit of the program's declarations as the walk made it or a cache handed it back: nothing of it is elaborated, and the term reads it as it reads any unit in scope. A report is placed and spelled by the text the term came from ([`closing_text`]).
fn close_over(
    judging: &Judging,
    (predecessors, unit): (Predecessors<'_>, &Unit),
    syntax: &SyntaxRegistry,
    (lowered, runner): (&PreparedText, Option<&Runner>),
    closing: Tail<'_>,
) -> (Concluded, Result<curios_core::Entrypoint, CompileError>) {
    profile!("close_over");
    let units = predecessors
        .units()
        .iter()
        .copied()
        .chain([unit])
        .collect::<Vec<_>>();
    let scope = Predecessors::over(&units);
    let (text, before) = closing_text((lowered, runner), scope, predecessors);
    let fixed = scope.fixed();
    let established = Established::placed(&scope.placed()).fixed(&fixed);
    let mut context = context_for(judging, syntax, text, before);

    let own = nothing();
    let elaborated = elaborate_and_zonk_program(
        &mut context,
        &established,
        &own,
        &[],
        text.minted(),
        closing,
    );
    // Under a test tail the written term is never elaborated, so nothing is concluded of it, and what is concluded of the runner is the compiler's to read.
    let concluded = match runner {
        None => context.observed().closing,
        Some(_) => Concluded::default(),
    };
    let closed = elaborated
        .map(|(_, entry)| entry.expect(WITHHELD_ONLY_WHEN_BROKEN))
        .map_err(|error| elaborator_refusal(&error, &own, &scope.lexicons(), text, before, syntax));

    (concluded, closed)
}

/// What a refusal of the term a program closes with, or of the unit of its declarations, is spelled and placed by: the program's lowering, whose tables spell a name and place a declaration, or, for a program read from Curios/Core, where its text writes each declaration and that term, with no lowering to spell a name by.
#[derive(Clone, Copy)]
pub enum Placing<'a> {
    Lowered(&'a PreparedText),
    Read(&'a Anchors),
}

impl<'a> Placing<'a> {
    /// Where a report is placed: the program's own declarations first, then those of `predecessors`, the units before it.
    fn anchors(self, predecessors: Predecessors<'a>) -> Vec<&'a Anchors> {
        match self {
            Placing::Lowered(text) => anchors_of(text, predecessors),
            Placing::Read(anchors) => std::iter::once(anchors)
                .chain(predecessors.anchors())
                .collect(),
        }
    }
}

/// What is erased of the term a program closes with, once it is judged.
#[derive(Clone, Copy)]
pub enum Erases<'a> {
    /// Nothing: a test program that schedules no test.
    Nothing,
    /// The term, a description the program performs.
    Program,
    /// The term over a call of a row no declaration states: a test program's, handed the call its runner answers.
    Handed(&'a Arc<ForeignFunction>),
}

/// The term `entry` closes the program with, over `scope`, the units before it and the unit of the program's declarations last, zonked and judged by the certifier; and, as `erases` states, erased and linked through the environment it was judged in, every refusal placed by `placing` over `predecessors`, the units before the text it came from.
///
/// **One walk.** Erasure reads the term through the environment the certifier judged it in, as it reads a unit (`compile_lowered`): that environment borrows the scope built here, so it cannot leave this call, and what was erased can. The linked program's termination flags are marked here, by every unit it was erased from, and nowhere else: erasure marks nothing, and nothing reads a flag before the back half compiles what this returns. See `curios_anf::Function::total`.
pub fn judged(
    judging: &Judging,
    (scope, predecessors): (Predecessors<'_>, Predecessors<'_>),
    syntax: &SyntaxRegistry,
    entry: curios_core::Entrypoint,
    (placing, erases): (Placing<'_>, Erases<'_>),
) -> Result<(Accepted<Program>, Option<Erasure>), CompileError> {
    let program = Program {
        declarations: nothing(),
        entrypoint: entry,
    };

    // The independent certifier's second opinion: each unit was walked when it was built and arrives here as environment, so only the term that closes the program is judged.
    let globals = globals(scope);
    let (rechecked, lender) = {
        profile!("certify_program");
        certify_program(&program, judging.budget, judging.hearing(syntax), &globals)
    };
    // The program as the certifier stated it, the one it is erased from: it refused nothing of it, so it accepted it.
    let program = match rechecked {
        Rechecked::Accepted(accepted) => *accepted,
        Rechecked::Refused(mut verdicts) => {
            open_methods(judging.budget, &lender, &mut verdicts[0].error);

            return Err(program_refusal(
                &verdicts[0],
                &program.declarations,
                &scope.lexicons(),
                &placing.anchors(predecessors),
                syntax,
                match placing {
                    Placing::Lowered(_) => Made::Elaborated,
                    Placing::Read(_) => Made::Written,
                },
            ));
        }
    };

    // The program's final term erased and linked with what it reaches of the units in scope, the unit of its own declarations the last of them: the module handed back holds that and no declaration the program does not reach.
    let erase = |handed: Option<&Arc<ForeignFunction>>| {
        let (filed, forms) = (scope.filed(), scope.erased());
        let places = Places::of(&program.as_program().declarations);
        let mut linked = erase_program(
            (&lender, judging.budget),
            Erasures::of(&certified_units(&filed), &forms),
            (&program.filed(&places), &program.closed()),
            handed,
            *syntax,
        )
        .map_err(|error| {
            let declarations = &program.as_program().declarations;
            match placing {
                Placing::Lowered(text) => erasure_refusal(
                    &error,
                    declarations,
                    &scope.lexicons(),
                    text,
                    predecessors,
                    syntax,
                ),
                Placing::Read(_) => erasure_reported(
                    &error,
                    declarations,
                    &scope.lexicons(),
                    &placing.anchors(predecessors),
                    syntax,
                ),
            }
        })?;
        for unit in &filed {
            linked.mark_total(unit);
        }

        Ok(linked.into_module())
    };
    let erased = match erases {
        Erases::Nothing => None,
        Erases::Program => Some(erase(None)),
        Erases::Handed(function) => Some(erase(Some(function))),
    };

    Ok((program, erased))
}

/// Put `entrypoint` to both checkers at what `tail` judges it at — the program contract, as a suite guarding a rule puts a program, or `False`, as `wonder --false` and the soundness board put a subject — and hand back every refusal the certifier reached over what the elaborator built: lowering, elaboration, the certifier. A refusal of either stage before it leaves no program to put to it.
///
/// The program is put whole, its declarations and the term that closes it elaborated as one module and judged as one. It stops under the certifier: erasure decides whether a program can be built, which is no part of whether its entry has the type it states.
pub fn examine_entrypoint(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    entrypoint: &Entrypoint,
    loader: &RootSource,
    tail: EntryTail,
) -> Result<Vec<Refuted>, Refused> {
    let lowered =
        lower_entry(predecessors, syntax, entrypoint, loader, &mut |_| {}).map_err(|reported| {
            Refused {
                error: None,
                reported,
            }
        })?;
    let own = lowered.anchors.clone();
    let (_, elaborated) =
        elaborate_lowered(judging, predecessors, syntax, lowered, tail, &mut |_| {});
    let program = elaborated?;

    // The independent certifier's second opinion: each predecessor was walked when it was built and arrives here as environment, so only what it does not already answer for is judged.
    let globals = globals(predecessors);
    let (rechecked, lender) = {
        profile!("certify_program");
        certify_program(&program, judging.budget, judging.hearing(syntax), &globals)
    };

    let anchors = std::iter::once(&own)
        .chain(predecessors.anchors())
        .collect::<Vec<_>>();
    let lexicons = predecessors.lexicons();

    Ok(rechecked
        .into_refusals()
        .into_iter()
        .map(|mut verdict| {
            open_methods(judging.budget, &lender, &mut verdict.error);

            Refuted {
                reported: program_refusal(
                    &verdict,
                    &program.declarations,
                    &lexicons,
                    &anchors,
                    syntax,
                    Made::Elaborated,
                )
                .reports()
                .to_vec(),
                verdict,
            }
        })
        .collect())
}

/// The back half of [`compile_entrypoint`]: from a verified erased module through optimization, explication into CPS, CPS optimization and the rebuild in place it settles, and wasm emission, observing every stage in order. Each works on the program whole, and no declaration is in hand, so a fault in one names the stage.
pub fn emit_from_anf(
    mut anf_module: curios_anf::Module,
    observe: &mut dyn FnMut(Stage<'_>),
) -> (curios_wasm::Module, ForeignStore) {
    profile!(EMIT_FROM_ANF);
    observe(Stage::Anf(&anf_module));

    // Shrink before anything is built: drop the items the program neither reaches nor runs for effect, so CPS's whole-module fixpoint sees only the live slice (see `curios_anf::optimize`). Not verified on entry: the link verified this very module.
    CompilerFault::during("the whole program, as Curios/ANF", || {
        curios_anf::optimize(&mut anf_module);
    });

    observe(Stage::AnfOptm(&anf_module));

    let cps_module =
        CompilerFault::during("the whole program, from Curios/ANF to Curios/CPS", || {
            explicate_module(&anf_module)
        });

    observe(Stage::Cps(&cps_module));

    let mut cps_optm_module = cps_module;
    let turns = CompilerFault::during("the whole program, as Curios/CPS", || {
        curios_cps::optimize(&mut cps_optm_module);
        curios_cps::rebuild_in_place(&mut cps_optm_module);
        // One solve of the value flow over the module the rebuild left reads the entry's turns and routes the frame bound's closure calls. After the rebuild, whose proof reads the native code exactly: putting a recursion's frames on the heap moves no read and adds no reader, so every rebuild it copies into a twin keeps the conditions it was proved under, and no value an entry returns changes.
        cps_optm_module
            .verify()
            .expect("invalid high CPS after the rebuild in place");
        let turns = cps_optm_module.entry_suspension();
        curios_cps::bound_frames(&mut cps_optm_module);

        turns
    });

    observe(Stage::CpsOptm(&cps_optm_module));

    let (wasm_module, imported) =
        CompilerFault::during("the whole program, to WebAssembly", || {
            into_wasm(&cps_optm_module, turns)
        });

    observe(Stage::Wasm {
        module: &wasm_module,
        from: &cps_optm_module,
    });

    (wasm_module, imported)
}

/// Compile one unit against `predecessors`: lower, elaborate, judge, erase, `told` the unit's lowering as soon as it is made, whatever its compile goes on to conclude, and `telling` how far its elaboration has come as it goes and its lowering where it is refused ([`Telling`]).
///
/// **The judgment sits between elaboration and erasure and that ordering is the point.** A module the certifier refuses never reaches erasure's budget, and a refusal reads as a refusal rather than as whatever erasure made of an ill-typed term.
///
/// **Over a baseline** (`over`, [`Over`]) what does not stand of the baseline is lowered, elaborated, judged and erased: each stage decides by its own record what it keeps. Over none, the unit is compiled whole.
pub fn compile_unit(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    source: &UnitSource<'_>,
    over: Option<Over<'_>>,
    told: &dyn Fn(&PreparedText),
    telling: Telling<'_>,
) -> Result<Unit, CompileError> {
    profile!("compile_unit");
    // A unit read from Curios/Core holds no lowering to lower over, so a unit over one is compiled whole.
    let over = over.filter(|over| over.baseline.text().is_some());
    let lowered = into_core_unit(
        source,
        &predecessors.text(),
        syntax,
        over.and_then(|over| Some((over.baseline.text()?, over.settled()))),
    )
    .map_err(|unlowered| CompileError::Failure(unlowered.reports()))?;
    told(&lowered);

    compile_lowered(judging, predecessors, syntax, lowered, over, None, telling)
        .map(|(unit, _)| unit)
}

/// The refusal of what opens a kept representation in what a declaration of the unit states to somebody it is closed to: the interface audit's rule, that a consumer sees everything a signature names, asked once elaboration has said which type each term opens.
///
/// Every record is asked, over a baseline as well: a `pub` written elsewhere moves who sees a declaration and elaborates nothing.
fn exposed_representations(lowered: &PreparedText, traces: &Traces) -> Option<curios_elab::Error> {
    let refused = traces
        .declarations()
        .flat_map(|(_, record)| &record.concluded().exposed)
        .filter_map(|opening| {
            let module = lowered.minted().island(&opening.kept);
            let seen = lowered.seen_beyond(&opening.by, &opening.askable, &module)?;

            Some(
                curios_elab::Error::exposed_representation(
                    [opening.by, seen],
                    opening.representation,
                    opening.kept,
                    opening.opened.clone(),
                )
                .at_opt(opening.at)
                .in_declaration([opening.by]),
            )
        })
        .collect::<Vec<_>>();

    (!refused.is_empty()).then(|| curios_elab::Error::batch(refused))
}

/// [`compile_unit`] from the unit's lowering on: elaborate, judge, erase. With `closing`, the unit is a program's declarations and the term that closes the program is elaborated in their walk and handed back beside the unit ([`Closing`]). Over a baseline (`over`) the lowering is one made over its baseline's.
pub fn compile_lowered(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    lowered: PreparedText,
    over: Option<Over<'_>>,
    closing: Option<Closing<'_>>,
    Telling {
        walked: listening,
        mut refused,
    }: Telling<'_>,
) -> Result<(Unit, Option<Closed>), CompileError> {
    let (tail, mut elaborated) = match closing {
        Some(Closing { tail, elaborated }) => (Some(tail), Some(elaborated)),
        None => (None, None),
    };

    // What the lowering made anew of its baseline and what it dropped. A mount says how every name of the unit is spelled, so a unit whose mounts moved keeps nothing.
    let revised = over.map(|over| {
        let relowered = match over.baseline.mounts() == lowered.mounts() {
            true => lowered
                .lowered_anew()
                .expect("a unit lowered over its baseline")
                .clone(),
            false => lowered.places().names().copied().collect(),
        };
        let dropped = lowered
            .dropped()
            .expect("a unit lowered over its baseline")
            .clone();

        (relowered, dropped)
    });

    let fixed = predecessors.fixed();
    let established = Established::placed(&predecessors.placed()).fixed(&fixed);
    // The baseline is the scope's last layer, answering for each declaration from where the walk keeps it.
    let established = match over {
        Some(Over {
            baseline, moved, ..
        }) => established.keeping(
            baseline.core(),
            baseline.places(),
            baseline.classifications(),
            baseline.traces(),
            moved,
        ),
        None => established,
    };
    let recompile = over.zip(revised.as_ref()).map(
        |(
            Over {
                baseline,
                candidates,
                ..
            },
            (relowered, dropped),
        )| Recompile {
            baseline: baseline.core(),
            places: baseline.places(),
            traces: baseline.traces(),
            readers: baseline.readers(),
            minted: baseline
                .text()
                .expect("a baseline is a unit a program wrote")
                .minted(),
            lowered_places: lowered.places(),
            relowered,
            dropped,
            candidates,
        },
    );
    let helpers = judging.helping();
    let (walked, mut observed) = elaborating_with_helpers(
        helpers,
        predecessors,
        &lowered,
        (judging.budget, *syntax),
        |helping| {
            elaborating(judging, syntax, &lowered, predecessors, |context| {
                listened(context, listening);
                if let Some(helping) = helping {
                    context.beside(helping);
                }
                match tail {
                    Some(tail) => elaborate_and_zonk_entry(
                        context,
                        &established,
                        recompile,
                        lowered.core(),
                        lowered.mounts(),
                        lowered.minted(),
                        tail,
                    ),
                    None => elaborate_and_zonk_unit(
                        context,
                        &established,
                        recompile,
                        lowered.core(),
                        lowered.mounts(),
                        lowered.minted(),
                    )
                    .map(|elaborated| (elaborated, None)),
                }
            })
        },
    );
    let walked = with_broken(
        lowered.broken(),
        walked.map_err(|error| {
            lowering_refusal(
                &error,
                &predecessors.lexicons(),
                &lowered,
                predecessors,
                syntax,
            )
        }),
    );
    let mut refuse = |lowered: &PreparedText, observed: &Observed, error: CompileError| {
        if let Some(refused) = &mut refused {
            refused(lowered, observed);
        }

        error
    };
    let (
        ElaboratedUnit {
            declarations: core,
            traces,
            recompiled,
        },
        entry,
    ) = walked.map_err(|error| refuse(&lowered, &observed, error))?;
    if let (Some(elaborated), Some(entry)) = (&mut elaborated, &entry) {
        elaborated(&core, entry);
    }
    if let Some(error) = exposed_representations(&lowered, &traces) {
        let refusal = lowering_refusal(
            &error,
            &predecessors.lexicons(),
            &lowered,
            predecessors,
            syntax,
        );
        observed.elaborated = Some((core, traces));
        return Err(refuse(&lowered, &observed, refusal));
    }

    let (placed, revision) = match (over, &revised, recompiled) {
        (
            Some(over),
            Some((_, dropped)),
            Some(Recompiled {
                places, readers, ..
            }),
        ) => {
            let revision = Revision {
                over,
                readers,
                dropped,
            };

            (places, Some(revision))
        }
        _ => (None, None),
    };
    // Where the module holds each name: its baseline's with what elaboration changed placed again, or made now where it was compiled whole or its items were put in order anew.
    let places = placed.unwrap_or_else(|| Places::of(&core));

    // The unit is erased through the environment that certified it. Over a baseline the certifier is told nothing of what was kept: it is handed the baseline whole and decides which of its verdicts stand, so its record covers every declaration of the new text and none it dropped.
    let globals = globals(predecessors);
    // The verdicts a cabinet holds, over a baseline, ahead of those the certifier's own helpers reach.
    let filed = over.and_then(|over| over.judgments());
    let (rechecked, lender) = certifying_with_helpers(
        helpers,
        &globals,
        (&core, traces.order()),
        judging.budget,
        |alongside| {
            let holders = filed
                .iter()
                .map(|filed| filed as Holder<'_>)
                .chain(alongside.holders.iter().copied())
                .collect::<Vec<_>>();

            certify_declarations(
                &core,
                judging.budget,
                judging.hearing(syntax),
                &globals,
                revision
                    .as_ref()
                    .map(|revision| revision.over.certified(&places)),
                Alongside {
                    holders: &holders,
                    ..alongside
                },
            )
        },
    );
    // The unit is the module the certifier stated, so every mark it carries is the walk's own.
    let core = match rechecked {
        Rechecked::Accepted(accepted) => *accepted,
        Rechecked::Refused(mut verdicts) => {
            open_methods(judging.budget, &lender, &mut verdicts[0].error);
            let refusal = certifier_refusal(
                &verdicts[0],
                &core,
                &predecessors.lexicons(),
                &anchors_of(&lowered, predecessors),
                syntax,
                Made::Elaborated,
            );
            // What elaboration established stands, the certifier's verdict on it being the refusal.
            observed.elaborated = Some((core, traces));
            return Err(refuse(&lowered, &observed, refusal));
        }
    };

    let (filed, erased) = (predecessors.filed(), predecessors.erased());
    let scoped = certified_units(&filed);
    let scope = Erasures::of(&scoped, &erased).fixed(&fixed);
    // Over a baseline, erasure decides what it keeps by its own record: an erased form stands where its declaration is the baseline's and everything its erasure read digests as it did.
    let earlier = revision
        .as_ref()
        .map(|Revision { over, .. }| over.baseline.filed());
    let baseline =
        revision
            .as_ref()
            .zip(earlier.as_ref())
            .map(|(Revision { over, dropped, .. }, earlier)| ErasedBaseline {
                certified: earlier,
                erased: over.baseline.erased(),
                dropped,
                moved: over.moved,
                candidates: over.candidates,
            });
    let erased = erase_unit(
        (&lender, judging.budget),
        scope,
        &core.filed(&places),
        baseline,
        *syntax,
    );
    let anf = erased.map_err(|error| {
        let refusal = erasure_refusal(
            &error,
            core.as_declarations(),
            &predecessors.lexicons(),
            &lowered,
            predecessors,
            syntax,
        );
        let erasing = Observed {
            elaborated: Some((core.as_declarations().clone(), traces.clone())),
            ..observed.clone()
        };

        refuse(&lowered, &erasing, refusal)
    })?;

    let unit = Unit::new(lowered, core, anf, traces, &observed).placing(places);
    Ok((
        match revision {
            Some(Revision { readers, .. }) => unit.reading(readers),
            None => unit,
        },
        entry.map(|entry| Closed {
            entry,
            concluded: observed.closing,
        }),
    ))
}

/// What a unit compiled over a baseline is judged and erased over, past its elaboration: the baseline, and who asked what of the unit's traces, with the names its lowering dropped.
struct Revision<'a> {
    over: Over<'a>,
    readers: Readers,
    dropped: &'a BTreeSet<Global>,
}

/// Where a judged unit is kept between compilations.
///
/// Declared here and implemented in `curios-verdict`, because the fold is what consults one and this crate must never learn what a project is. What crosses the boundary is a unit — never a path, never a manifest, and never a key this crate would have to know how to build.
///
/// **A unit handed back is one that was judged when it was recorded, and taking it is taking that on trust.** That is a change to what the compiler believes rather than an optimization of what it does, which is why the argument for it lives in [Cached verdicts](../../documentation/design/soundness/cached-verdicts.md) rather than here: the implementation chooses the key, and the key is the whole of what the argument rests on.
pub trait Cache {
    /// The unit already recorded for `source`, if one is.
    fn get(&self, source: &UnitSource<'_>) -> Option<Unit>;

    /// A unit to compile `source` over when it is not a hit: one this cache holds from an earlier text of the same sources, or `offered`, which whoever assembled the fold offers for this source — the archived unit, for a package taking a prelude root's place. `None`, the default, is a whole compile, whatever was offered.
    ///
    /// **Offered rather than imposed, and lent rather than handed over.** The cache decides whether the unit is compiled over the offer, and a cache holding something nearer copies nothing. Whatever tree the package is, the offer is a correct baseline: an item is reused only where its lowered form matches the offered one and nothing it reaches changed, so a tree far from the archive's is simply a larger closure.
    ///
    /// **What came of a baseline is handed to `put` like any other unit**, and is one: a unit compiled over a baseline is stored as the bytes a whole compile of the same text stores, so a cache that answers may file it where it would file the other. The cabinet's own cache answers, for a build and for a question alike; a cache that keeps the default compiles whole.
    fn baseline(&self, source: &UnitSource<'_>, offered: Option<&Unit>) -> Option<Earlier> {
        let _ = (source, offered);
        None
    }

    /// Record what `source` compiled to, answering whether it was, and why not where it was not: an error where the record could not be written, and [`Took::Skipped`] where this cache chose to write none. Best effort: a unit nothing recorded costs the next compilation the work and nothing else, so the fold says what was answered ([`Progress::Filed`]) and goes on.
    ///
    /// **A unit nothing recorded is invisible unless this is said.** Every compilation would compile it again, and read as a compiler that is slow.
    fn put(&self, source: &UnitSource<'_>, unit: &Unit) -> io::Result<Took>;
}

/// What came of handing a [`Cache`] something to record, where writing it met no error.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Took {
    /// It is recorded, for the next compilation to take.
    Stored,
    /// The cache chose not to record it, for this reason: a record of it would vouch for what nothing could show again.
    Skipped(String),
    /// The cache has no place for it: none is kept behind it, or none is named for what it was handed.
    Nowhere,
}

/// A unit to compile another text of its sources over, with what it was compiled after and what the cache holds of what was made before: what a cache offers the fold on a miss.
pub struct Earlier {
    pub unit: Unit,
    pub after: After,
    /// What a declaration's elaboration, an item's erasure and its verdict may be taken from (`compile_unit`): `None` for a cache that keeps nothing of the kind.
    pub candidates: Option<Rc<dyn Candidates>>,
}

/// Which units in scope a baseline was compiled after, as whoever offers it can say.
///
/// What a baseline read of a unit it was compiled after stands, and what it read of any other is asked again, by each stage of its own record (`compile_unit`). So the answer decides how much is asked and nothing of what is concluded: an offer that names fewer units than it could asks more.
pub enum After {
    /// Every unit in scope: the baseline is an image of the unit as it stands among them.
    Scope,
    /// The units in scope claiming these prefixes, each as its unit claims them, and no other.
    Units(Vec<Vec<Qualifier>>),
}

impl After {
    /// Whether `unit`, in scope, is other than the one the baseline was compiled after. The compiler's own never is: a baseline is offered by the compiler that made it ([`Unit::fixed`]).
    pub fn moved(&self, unit: &Unit) -> bool {
        match self {
            After::Scope => false,
            After::Units(units) => {
                !unit.fixed()
                    && !units.iter().any(|prefixes| {
                        unit.mounts()
                            .iter()
                            .map(|mount| &mount.prefix)
                            .eq(prefixes.iter())
                    })
            }
        }
    }
}

/// Compile `sources` in dependency order, each against `base` and everything before it — the fold this whole design is named for.
///
/// Returns the units it produced, not the ones it was given: the caller owns `base` and this cannot take it. The predecessors are rebuilt per step from pointers to both, which is free.
///
/// A `cache` short-circuits the step entirely: a recorded unit was judged when it was recorded, so neither elaboration nor the certifier re-runs for it. `None` compiles everything, which is what every caller without a project does.
///
/// Each source arrives beside the baseline its assembler offers for it — `None` for every unit but one taking a prelude root's place, which is decided where the sources are built rather than recognized here. The offer goes to `cache` on a miss, which decides what becomes of it, and with no cache nothing is taken.
///
/// None of `sources` is the fold's subject, so no listener is told of them, and no plan is announced here: the fold that calls this announces one for every unit it compiles ([`Progress::Planned`]), and compiles its subject after them by `compile_subject`.
pub fn compile_units(
    judging: &Judging,
    base: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    sources: &[(UnitSource<'_>, Option<&Unit>)],
    cache: Option<&dyn Cache>,
    progress: &mut dyn FnMut(Progress<'_>),
) -> Result<Vec<Unit>, CompileError> {
    let mut produced: Vec<Unit> = Vec::new();

    for (source, offered) in sources {
        let predecessors = base
            .units()
            .iter()
            .copied()
            .chain(produced.iter())
            .collect::<Vec<_>>();
        let unit = fold_step(
            judging,
            &predecessors,
            syntax,
            (source, *offered),
            cache,
            progress,
            Listeners::default(),
        )?;
        produced.push(unit);
    }

    Ok(produced)
}

/// Compile `source`, a fold's subject unit, against `base`, everything the fold compiled before it, telling `listeners` of it: its lowering as soon as it is made or restored, its declarations as elaboration established them, and its findings where it is refused ([`Listeners`]). It announces no plan, as [`compile_units`] announces none: the fold that calls it planned the subject with its scope.
pub fn compile_subject(
    judging: &Judging,
    base: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    source: (&UnitSource<'_>, Option<&Unit>),
    cache: Option<&dyn Cache>,
    progress: &mut dyn FnMut(Progress<'_>),
    listeners: Listeners<'_>,
) -> Result<Unit, CompileError> {
    fold_step(
        judging,
        base.units(),
        syntax,
        source,
        cache,
        progress,
        listeners,
    )
}

/// One unit of a fold: `source` taken from `cache`, or compiled against `predecessors` over the baseline `cache` gives for it, `offered` being what the fold's assembler offers, announced to `progress`, handed to `cache`, and told to `listeners`.
fn fold_step(
    judging: &Judging,
    predecessors: &[&Unit],
    syntax: &SyntaxRegistry,
    (source, offered): (&UnitSource<'_>, Option<&Unit>),
    cache: Option<&dyn Cache>,
    progress: &mut dyn FnMut(Progress<'_>),
    listeners: Listeners<'_>,
) -> Result<Unit, CompileError> {
    let told = |text: &PreparedText| {
        if let Some(read) = listeners.read {
            read(predecessors, text, None);
        }
    };

    // Announced *after* the cache is consulted and *before* the work, so a reported operation is one that is actually about to happen and its timing starts where it does.
    let (hit, baseline) = held(source, offered, cache);
    if let Some(unit) = hit {
        progress(Progress::Reused(&source.prefix()));
        // A unit read from Curios/Core holds no lowering to tell of.
        if let Some(text) = unit.text() {
            told(text);
            if let Some(tell) = listeners.elaborated {
                tell(
                    predecessors,
                    text,
                    unit.core(),
                    unit.traces(),
                    &Concluded::default(),
                    Some(unit.certification()),
                );
            }
        }
        answered(source, &unit)?;

        return Ok(unit);
    }

    let prefix = source.prefix();
    let compiled = source.compiled();
    progress(match &baseline {
        Some(_) => Progress::Recompiling {
            unit: &prefix,
            compiled,
        },
        None => Progress::Compiling {
            unit: &prefix,
            compiled,
        },
    });

    // A refused subject's findings, its lowering's lints and what its elaboration held, for whoever is told of them.
    let mut findings = None;
    let mut refused = |text: &PreparedText, observed: &Observed| {
        findings = Some(Findings::of_text(text, observed));
        if let (Some(tell), Some((elaborated, traces))) =
            (listeners.elaborated, &observed.elaborated)
        {
            tell(
                predecessors,
                text,
                elaborated,
                traces,
                &observed.closing,
                None,
            );
        }
    };
    let mut walked = |walked: Walked<'_>| {
        progress(Progress::Walked {
            unit: &prefix,
            done: walked.done,
            of: walked.of,
            on: walked.on,
        });
    };
    let moved = baseline.as_ref().map(|earlier| {
        predecessors
            .iter()
            .map(|unit| earlier.after.moved(unit))
            .collect::<Vec<_>>()
    });
    let compiled = compile_unit(
        judging,
        Predecessors::over(predecessors),
        syntax,
        source,
        baseline
            .as_ref()
            .zip(moved.as_deref())
            .map(|(earlier, moved)| Over {
                baseline: &earlier.unit,
                moved,
                candidates: earlier.candidates.as_deref(),
            }),
        &told,
        Telling {
            walked: Some(&mut walked),
            refused: Some(&mut refused),
        },
    );
    let unit = match compiled {
        Ok(unit) => {
            if let (Some(tell), Some(text)) = (listeners.elaborated, unit.text()) {
                tell(
                    predecessors,
                    text,
                    unit.core(),
                    unit.traces(),
                    &Concluded::default(),
                    Some(unit.certification()),
                );
            }

            unit
        }
        Err(error) => {
            if let (Some(tell), Some(findings)) = (listeners.refused, findings) {
                tell(findings);
            }
            return Err(error);
        }
    };
    progress(Progress::Compiled { unit: &prefix });

    // Announced on its own: what a cache does with a unit is no part of compiling it, and it is where a large unit's record is made.
    if let Some(cache) = cache {
        file(source, (&prefix, &unit), cache, progress);
    }

    answered(source, &unit)?;

    Ok(unit)
}

/// What a compilation of `source` starts from: the unit `cache` holds for it, or the baseline `cache` compiles it over, `offered` being what whoever assembled the fold offers for the source. A baseline is asked for only on a miss: a hit is the empty case of a recompile, where nothing changed and everything is reused.
fn held(
    source: &UnitSource<'_>,
    offered: Option<&Unit>,
    cache: Option<&dyn Cache>,
) -> (Option<Unit>, Option<Earlier>) {
    let hit = profile!("cache::get" => cache.and_then(|cache| cache.get(source)));
    let baseline = match hit {
        Some(_) => None,
        None => profile!(
            "cache::baseline" => cache.and_then(|cache| cache.baseline(source, offered))
        ),
    };

    (hit, baseline)
}

/// The program `source` is, lowered over `earlier`, the unit [`held`] of its declarations with whether every unit in scope is one it was compiled after: on every compile, over whatever earlier unit there is, the final term being no part of a unit and a declaration whose text and resolutions stand being the earlier one's.
fn lower_program(
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    source: &UnitSource<'_>,
    earlier: Option<(&Unit, bool)>,
) -> Result<(PreparedText, curios_core::Entrypoint<Lowered>), CompileError> {
    into_core_entry(
        source,
        &predecessors.text(),
        syntax,
        // A unit read from Curios/Core offers no lowering to lower over, so a program is lowered whole over one.
        earlier.and_then(|(unit, settled)| unit.text().map(|text| (text, settled))),
    )
    .map_err(|unlowered| CompileError::Failure(unlowered.reports()))
}

/// `source` lowered over `predecessors` and no further, handed to `then`: the unit's text stage, and beside it the term a program closes with, as the lowering wrote it, where `source` is one. A mounted unit `cache` holds is read as it stands; any other source is lowered over what `cache` holds or offers for it, a declaration whose text and resolutions stand being the earlier unit's.
///
/// **What a question about what is written reads.** A written name is resolved where it is lowered, so nothing here elaborates, judges or erases, nothing is handed to `cache`, and a subject that would be refused answers as one that checks: the outer refusal is a subject that did not lower.
pub fn lower_subject<T>(
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    source: &UnitSource<'_>,
    offered: Option<&Unit>,
    cache: Option<&dyn Cache>,
    then: impl FnOnce(&PreparedText, Option<&curios_core::Entrypoint<Lowered>>) -> T,
) -> Result<T, CompileError> {
    let (hit, baseline) = held(source, offered, cache);
    // Whether every unit in scope is one `earlier` was compiled after.
    let settled = |earlier: &Earlier| {
        predecessors
            .units()
            .iter()
            .all(|unit| !earlier.after.moved(unit))
    };
    if source.is_entry() {
        // A hit was compiled after the units in scope, which is what made it one.
        let earlier = hit.as_ref().map(|unit| (unit, true)).or(baseline
            .as_ref()
            .map(|earlier| (&earlier.unit, settled(earlier))));
        let (lowered, entry) = lower_program(predecessors, syntax, source, earlier)?;

        return Ok(then(&lowered, Some(&entry)));
    }

    let text = predecessors.text();
    // A unit read from Curios/Core holds no lowering, so where one is held or offered the source is lowered whole.
    let hit = hit.filter(|unit| unit.text().is_some());
    let baseline = baseline.filter(|earlier| earlier.unit.text().is_some());
    Ok(match (hit.as_ref().and_then(Unit::text), baseline) {
        (Some(lowered), _) => then(lowered, None),
        (None, baseline) => then(
            &into_core_unit(
                source,
                &text,
                syntax,
                baseline.as_ref().map(|earlier| {
                    (
                        earlier
                            .unit
                            .text()
                            .expect("a baseline holding no lowering is not offered"),
                        settled(earlier),
                    )
                }),
            )
            .map_err(|unlowered| CompileError::Failure(unlowered.reports()))?,
            None,
        ),
    })
}

/// Hold what `source`'s package says a module answers to the `foreign` declarations of `unit`, a unit compiled now or restored alike.
///
/// A manifest names a declaration from its package's own root, so a claim lies under the unit's prefix by its spelling. Whether it names a `foreign` is asked here, of what the unit's items are declared as, which restores none of them, so a manifest that has not caught up with a source file is refused where its unit is compiled and before the program that would reach the row.
fn answered(source: &UnitSource<'_>, unit: &Unit) -> Result<(), CompileError> {
    let items = &unit.core().items;
    let foreigns = LazyCell::new(|| {
        items
            .places()
            .flat_map(|place| items.declared(place))
            .filter(|(_, declared)| *declared == curios_core::Declared::Foreign)
            .filter_map(|(name, _)| name.authored().map(Authored::join))
            .collect::<Vec<_>>()
    });
    for (declaration, row) in source.answered() {
        if !foreigns.iter().any(|name| name == declaration) {
            let declared = foreigns
                .iter()
                .map(|name| format!("`{name}`"))
                .collect::<Vec<_>>();

            let mut said = Said::line("unknown declaration");
            said.stating(format_args!(
                "the foreign row `{row}` says an export answers `{declaration}`"
            ));
            said.stating(format_args!(
                "`{}` declares no such `foreign`",
                source.prefix().join()
            ));
            said.stating(match declared.is_empty() {
                true => "it declares none".to_string(),
                false => format!("it declares: {}", declared.join(", ")),
            });

            return Err(CompileError::Failure(vec![Report::about(
                About::Named(row.clone()),
                said,
            )]));
        }
    }

    Ok(())
}

/// Told a subject's lowering as soon as it is made — or restored, where the cabinet held the unit — beside the units it was lowered against and, for a program, the term it closes with: what a question about what the subject writes reads, whatever the rest of its compile goes on to conclude.
///
/// **What was produced, told once, for the subject alone.** Beside [`Progress`] and the [`Stage`] observer rather than inside either: the first reports what is happening and the second the rungs `wonder --stage` prints, while this hands a reader the lowering a refused subject still has, so a question about what a file writes is answered from the check that compiled it.
pub type ReadLowering<'a> =
    &'a dyn Fn(&[&Unit], &PreparedText, Option<&curios_core::Entrypoint<Lowered>>);

/// Told the findings of a fold's subject where its compile is refused: its lowering's lints, and the binder lints its elaboration held whatever it concluded — what a question about a refused library reports beside the refusal, as a refused program's are reported beside its verdict ([`Checked`]).
pub type ReadRefusal<'a> = &'a dyn Fn(Findings);

/// Told a subject's declarations as elaboration established them, beside the units it was compiled against and its lowering: the module of the unit made or restored, with what elaboration concluded of each declaration (its traces) and, after them, of the term a program closes with, nothing where it was refused or there is none, and the record the certifier filed of the module, or where its compile is refused, the declarations that elaborated, with none ([`Observed::elaborated`]) — what a question about a place answers a declaration of the subject's own from, whatever its compile concluded. Told nothing where elaboration established nothing: a subject refused before its declarations were walked.
pub type ReadElaborated<'a> = &'a dyn Fn(
    &[&Unit],
    &PreparedText,
    &curios_core::Declarations,
    &Traces,
    &Concluded,
    Option<&curios_unit::Certification>,
);

/// What a fold's subject unit is compiled telling ([`compile_subject`]): its lowering as soon as it is made or restored, its declarations as elaboration established them, and its findings where it is refused.
#[derive(Clone, Copy, Default)]
pub struct Listeners<'a> {
    pub read: Option<ReadLowering<'a>>,
    pub elaborated: Option<ReadElaborated<'a>>,
    pub refused: Option<ReadRefusal<'a>>,
}

/// What the fold is doing, for a caller that reports it.
///
/// Each event names the unit it is of, so none means anything by the one before it: the fold compiles one unit at a time today, and a reader holds whatever number of units is open.
///
/// Deliberately separate from the [`Stage`] observer, which belongs to `wonder --stage`: one reports *what is happening* and the other *what was produced*, and a caller wants either without the other.
pub enum Progress<'a> {
    /// The fold is about to take this many mounted units, each compiled or taken from the cabinet, in the order it takes them.
    Planned { units: usize },
    /// A unit is about to be compiled, named by the prefix it claims, the empty one for a module checked on its own, with what it is compiled for: built, or tested, its tests with it.
    Compiling {
        unit: &'a Qualifier,
        compiled: Compiled,
    },
    /// A unit is about to be compiled over a baseline — an earlier compilation of its sources, every item the edit did not reach reused from it — named and stated as a [`Progress::Compiling`] is, and followed by [`Progress::Compiled`] as one is.
    Recompiling {
        unit: &'a Qualifier,
        compiled: Compiled,
    },
    /// The entry program is about to be compiled. Its declarations are a unit of their own, `held` where the cache handed them back, on which its final term alone is elaborated anew. Unnamed: it owns the empty prefix, so only the caller knows what was asked for.
    Entry { held: bool },
    /// A mounted unit came from the cabinet instead; nothing is compiled for it, and no [`Progress::Compiled`] follows.
    Reused(&'a Qualifier),
    /// `unit`'s check has come this far: `done` of the `of` declarations its walk holds are finished, and it is asking for `on`, where it is asking for one ([`Walked`]). Told as each declaration is asked for and as each finishes; a unit by the prefix it claims, the empty one for a program and for a module checked on its own.
    Walked {
        unit: &'a Qualifier,
        done: usize,
        of: usize,
        on: Option<&'a Global>,
    },
    /// `unit` finished compiling: a unit by the prefix it claims, the empty one for a program and for a module checked on its own.
    Compiled { unit: &'a Qualifier },
    /// `unit`, just compiled, is about to be handed to the cache, which records what it compiled to and what each of its items read: a unit by the prefix it claims, and a program's own declarations by the empty one, once the program is accepted. Sent only where the fold has a cache, and followed by [`Progress::Filed`].
    Filing { unit: &'a Qualifier },
    /// The cache was handed `unit`, and answered what it `took` of it.
    Filed {
        unit: &'a Qualifier,
        took: io::Result<Took>,
    },
}

/// What a caller is told of a program's compile as it goes: each rung it produced ([`Stage`]), its lowering, as soon as it is made ([`ReadLowering`]), and the step the program announces itself with ([`Progress::Entry`]), which says what only its compile knows.
///
/// Each is lent, and none is a type of the caller's: the driver is one piece of code whoever listens to it, where a closure's own type would have it compiled again for every caller there is, in the crate that calls it.
pub struct Told<'a> {
    pub observe: &'a mut dyn FnMut(Stage<'_>),
    pub read: Option<ReadLowering<'a>>,
    pub elaborated: Option<ReadElaborated<'a>>,
    pub progress: &'a mut dyn FnMut(Progress<'_>),
}

/// A program compiled under its tail, with what a test program's tail read: what [`Fold::tests`](crate::Fold::tests) hands back, and, its modules empty, what a program's compile is.
#[derive(Debug)]
pub struct TestProgram {
    /// Every test in scope, module by module, scheduled or skipped, in the order the tail runs them — the report metadata execution alone cannot recover. A test's index among every module's scheduled tests is the one it is run at.
    pub modules: Vec<TestModule>,
    /// Each prefix the tail selects tests at or under that selects none: what a run refuses where no subject's tail selects anything at it.
    pub unmatched: Vec<Qualifier>,
    /// The program and the rows it imports — `None` for a test tail that schedules no test, since a program running nothing is built past nothing but the certifier's judgment of it.
    pub compiled: Option<(curios_wasm::Module, ForeignStore)>,
}

/// Why a program's compile holds the program: only a test tail scheduling nothing leaves it unbuilt.
const A_PROGRAM_IS_BUILT: &str = "a program closing with its own term is built";

impl TestProgram {
    /// The program, from the compile of one closing with its own term.
    pub(crate) fn built(self) -> (curios_wasm::Module, ForeignStore) {
        self.compiled.expect(A_PROGRAM_IS_BUILT)
    }
}

/// The span a program's compile opens, from its parse to its wasm module.
pub const COMPILE_ENTRYPOINT: &str = "compile_entrypoint";

/// The span `emit_from_anf` opens: the back half, from the erased module to the emitted one.
pub const EMIT_FROM_ANF: &str = "emit_from_anf";

/// Compile the program `source` is through the full pipeline under `tail` to a wasm module, telling the caller what `told` asks for: every [`Stage`] in order, and the program's lowering where it reads one. Beside the program, a test tail answers the tests it schedules and every test in scope; one scheduling no test is judged and built no further.
///
/// The program comes with the [`ForeignStore`] of the rows it reaches among the `foreign` declarations of its own and of every predecessor ([`TestProgram::built`]) — an embedder that will run the module builds its `ffi`-tier bindings (`curios-native`'s `ForeignBindings`) from exactly this store, or drops it when the program declares none. Binaryen optimization and Cranelift precompilation are deliberately *not* here — they live downstream in the `curios` crate (`to_cwasm`), keeping this crate free of native backends.
///
/// Production erases over the archived prelude's erased forms: the program's declarations are compiled as the unit they are, taken from `cache` where it holds them and handed to it where they were compiled, only the term that closes the program is erased beside them, the program is linked from what that term reaches, the ANF optimizer shrinks and rebases the module, and explication makes every encoding decision once (see `curios_explicate::explicate_module`).
///
/// **`source` is borrowed, so the caller still owns the loader it was made over when this returns.** Resolution records what it read through `&self` — the log is interior-mutable precisely so that lowering never has to thread `&mut` — and a caller filing what this compilation produced needs that log *after* the fold, exactly as it needs the cache handle's refusal after the fold.
pub fn compile_entrypoint(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    source: &UnitSource<'_>,
    cache: Option<&dyn Cache>,
    tail: EntryTail,
    told: Told<'_>,
) -> Result<TestProgram, CompileError> {
    profile!(COMPILE_ENTRYPOINT);
    let Told {
        observe,
        read,
        elaborated,
        progress,
    } = told;
    // Compiling reports no lint, so the findings go unread.
    let (_, entered) = enter(
        judging,
        predecessors,
        syntax,
        source,
        cache,
        tail,
        Told {
            observe: &mut *observe,
            read,
            elaborated,
            progress,
        },
    )?;
    let mut entered = entered?;
    let compiled = match entered.erased.take() {
        None => None,
        Some(anf_module) => {
            let anf_module = anf_module?;

            // What an embedder is handed is the rows the module imports, which the emitter knows as it writes them: a program asks for an implementation of what it reaches, so a row a dependency declares and nothing calls costs its consumers nothing — no module read, linked or carried in an executable.
            Some(emit_from_anf(anf_module, observe))
        }
    };

    Ok(TestProgram {
        modules: entered.modules,
        unmatched: entered.unmatched,
        compiled,
    })
}
