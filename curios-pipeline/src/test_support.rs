//! The puts: a program handed to the checkers with the fixed prelude in scope, and the scope Curios/Core is read over in front of it, for the suites that judge what the checkers judge. Beside them, a unit read from Curios/Core compiled over a baseline, which no command does and the soundness board's histories do; the library edited and compiled, whole and over its baseline, for the suites and the bench (`standard`); and what a unit stores, taken apart so that two can be held to one another (`stored`).
//!
//! Behind the `test-support` feature, so no build that ships holds it, and compiled for this crate's own tests.

mod standard;
pub use standard::{
    Edit, Tables, compiled_whole, declarations, differences, edits, elaborated_above,
    elaborated_over, recompiled_over,
};

mod stored;
pub use stored::{
    Filings, StoredApart, asked_stored, lowering_stored, restored, stored_apart, traces_stored,
};

use {
    crate::{
        CompileError, Earlier, ElaboratedProgram, EnteredText, EntryTail, Examined, Judging,
        Obligation, Over, Read, Refused, Unmade, elaborate_entry, enter_core_text,
        examine_entrypoint, globals, globals_after, lower_entry,
    },
    curios_cert::{
        Alongside, Records, Refusal, certify_definitions, certify_program, test_support::concluded,
    },
    curios_common::{Mount, Source, SyntaxRegistry},
    curios_core::{Certification, Global, Item, Places, Program, Totality},
    curios_elab::{Context, Established},
    curios_module::RootSource,
    curios_module::SYNTAX,
    curios_prelude::with_prelude,
    curios_surface::Entrypoint,
    curios_surface::FormScope,
    curios_surface::Lowered,
    curios_unit::{Predecessors, Unit},
    std::collections::BTreeMap,
};

/// [`compile_read`](crate::compile_read) over `earlier`, the unit a cabinet offers for the text's earlier spelling: the certifier is handed its module and record whole and adopts each verdict that still stands, the units in scope it was not compiled after being moved, as a recompile over a baseline is judged (`Over::certified`). No command reads Curios/Core over a baseline, so the soundness board's histories, which walk a unit's text step by step, compile it here.
pub fn compiled_read_over(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    mounts: Vec<Mount>,
    read: &Read,
    earlier: &Earlier,
) -> Result<Unit, Unmade> {
    let moved = predecessors
        .units()
        .iter()
        .map(|unit| earlier.after.moved(unit))
        .collect::<Vec<_>>();
    let globals = globals_after(predecessors, &moved);
    let places = Places::of(&read.definitions);
    let over = Over {
        baseline: &earlier.unit,
        moved: &moved,
        candidates: earlier.candidates.as_deref(),
    };
    let filed = over.judgments();
    let (rechecked, certifier) = certify_definitions(
        &read.definitions,
        judging.budget,
        judging.hearing(syntax),
        &globals,
        Some(over.certified(&places)),
        Alongside {
            records: &filed
                .iter()
                .map(|filed| filed as Records<'_>)
                .collect::<Vec<_>>(),
            settling: None,
        },
    );

    read.made(rechecked, certifier, predecessors, mounts, syntax)
}

/// Put `program` to the independent certifier with `predecessors` already in scope, so only what its units do not already answer for is judged — their own items resting on the verdict recorded when each was built: the compile path's rechecking, in the environment [`globals`] assembles for it, for a suite that puts a program whole.
pub fn recheck(
    program: &Program,
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
) -> Vec<Refusal> {
    certify_program(
        program,
        judging.budget,
        judging.hearing(syntax),
        &globals(predecessors),
    )
    .0
    .into_refusals()
}

/// A program type-checked and not yet put to the certifier.
#[derive(Debug)]
pub struct Typechecked {
    pub program: Program,
    /// Type totality and proof totality as the elaborator decided them over the program, reported rather than raised. Empty when it carries none.
    pub obligations: Vec<Obligation>,
    /// The verdict the elaborator recorded of each definition the program declares.
    pub totalities: BTreeMap<Global, Totality>,
}

/// Lower and type-check `entrypoint` as a compilation does, stopping short of the certifier, with the erasure obligations reported rather than raised.
///
/// The elaborated program comes back even when this stage's own type and proof totality refuse it, which is what lets one program be put to *both* checkers: `curios-cert` decides the same two obligations independently, and a program only this side refuses would otherwise yield no module for the certifier to judge — leaving the most consequential disagreement, the trusted base resting on an elaborator-only analysis, unobservable. What the program's tail is checked against is the compile path's, the entry's `Io({})` contract, which both read off `state`; what differs is that the program is elaborated whole here, its declarations and its final term as one module, where a compilation takes the declarations as the unit they are.
///
/// Each refusal carries the elaborator's error as it raised it beside the diagnostic a compilation prints, since rendering is where a consumer that matches the error's variant would lose it. A caller that wants the certifier's opinion on the result puts it to [`recheck`], which supplies the same environment `compile_entrypoint` does rather than re-walking the standard library.
///
/// `edit` is made to the program as it was lowered, before it is elaborated: what a test puts in a declaration's place that no program could write ([`typecheck_edited_with_prelude`]).
pub fn typecheck_entrypoint(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    entrypoint: &Entrypoint,
    loader: &RootSource,
    edit: impl FnOnce(&mut Program<Lowered>),
) -> Result<Typechecked, Refused> {
    let mut lowered =
        lower_entry(predecessors, syntax, entrypoint, loader, &mut |_| {}).map_err(|reported| {
            Refused {
                error: None,
                reported,
            }
        })?;
    edit(&mut lowered.program);

    let established = Established::placed(&predecessors.placed());
    let mut context = Context::new(judging.budget, *syntax);
    context.hear(judging.spelled_hearing(syntax));
    let ElaboratedProgram {
        program,
        obligations,
        traces: _,
    } = elaborate_entry(
        &mut context,
        &established,
        predecessors,
        lowered,
        EntryTail::Program,
        &mut |_| {},
    )?;

    let totalities = program
        .definitions
        .items
        .iter()
        .flat_map(Item::declared_names)
        .filter_map(|name| Some((name, context.filed_totality(&name)?)))
        .collect();

    Ok(Typechecked {
        program,
        obligations,
        totalities,
    })
}

/// The scope Curios/Core is read over with the fixed prelude in front of it: the entries the prelude's items hold, as a unit's lowering is handed those of the units before it.
pub fn prelude_form_scope() -> FormScope {
    with_prelude(|prelude| FormScope::over(SYNTAX, prelude.iter().map(|unit| unit.core())))
}

/// The Curios/Core `text` entered over the fixed prelude as `check` enters a `.crsc` ([`enter_core_text`]): read, compiled as a unit, and the term it closes with judged at the program contract, all by the certifier.
pub fn enter_core_text_with_prelude(
    judging: &Judging,
    text: &str,
) -> Result<EnteredText, CompileError> {
    with_prelude(|prelude| {
        enter_core_text(
            judging,
            Predecessors::over(prelude),
            &SYNTAX,
            &Source::inline(text),
            &mut |_| {},
            &mut |_| {},
        )
    })
}

/// Lower and type-check `entrypoint` against the fixed prelude, stopping short of the certifier. See [`typecheck_entrypoint`].
pub fn typecheck_with_prelude(
    judging: &Judging,
    entrypoint: &curios_surface::Entrypoint,
    loader: &curios_module::RootSource,
) -> Result<Typechecked, Refused> {
    with_prelude(|prelude| {
        typecheck_entrypoint(
            judging,
            Predecessors::over(prelude),
            &SYNTAX,
            entrypoint,
            loader,
            |_| {},
        )
    })
}

/// [`typecheck_with_prelude`] with `edit` made to the program as it was lowered, before it is elaborated: a term in a declaration's place that no program could write, as one naming a declaration its module keeps private, which the procedure that proves a bound writes and resolution refuses written.
pub fn typecheck_edited_with_prelude(
    judging: &Judging,
    entrypoint: &curios_surface::Entrypoint,
    edit: impl FnOnce(&mut Program<Lowered>),
) -> Result<Typechecked, Refused> {
    with_prelude(|prelude| {
        typecheck_entrypoint(
            judging,
            Predecessors::over(prelude),
            &SYNTAX,
            entrypoint,
            &RootSource::none(),
            edit,
        )
    })
}

/// Put `entrypoint` to both checkers at what `tail` judges it at, against the fixed prelude, and hand back what each said. See [`examine_entrypoint`].
pub fn examine_with_prelude(
    judging: &Judging,
    entrypoint: &curios_surface::Entrypoint,
    loader: &curios_module::RootSource,
    tail: EntryTail,
) -> Result<Examined, Refused> {
    with_prelude(|prelude| {
        examine_entrypoint(
            judging,
            Predecessors::over(prelude),
            &SYNTAX,
            entrypoint,
            loader,
            tail,
        )
    })
}

/// [`recheck_with_prelude`] beside what the certifier concluded of each definition of `program`, refused or not ([`concluded`]).
pub fn concluded_with_prelude(
    program: &Program,
    judging: &Judging,
) -> (Vec<Refusal>, Certification) {
    with_prelude(|prelude| {
        concluded(
            program,
            judging.budget,
            &globals(Predecessors::over(prelude)),
        )
    })
}

/// Put `program` to the independent certifier with the fixed prelude in scope. See [`recheck`].
pub fn recheck_with_prelude(
    program: &curios_core::Program,
    judging: &Judging,
) -> Vec<curios_cert::Refusal> {
    with_prelude(|prelude| recheck(program, judging, Predecessors::over(prelude), &SYNTAX))
}
