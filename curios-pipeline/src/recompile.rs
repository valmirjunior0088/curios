//! One unit compiled over a baseline: lowered whole, and each declaration kept as the baseline holds it where nothing its elaboration asked there moved, with every other elaborated and judged; and each erased form kept where what its erasure read digests as it did.
//!
//! **A baseline is a [`Unit`] compiled from an earlier text of the same sources**, handed in by whatever the fold consults; nothing here knows where it came from. Which of its declarations stand is decided by no one stage for another. The lowering keeps a declaration whose text and resolutions stand, makes the unit a version of the baseline's, and says which it lowered anew (`PreparedText::lowered_anew`). The elaborator walks what those could reach, through who asked what of the baseline's traces (`curios_elab::Traces`), keeps every declaration none of them reached without asking it, and keeps a reached one where nothing it asked moved, so an edit elaborates again what read the part it changed and nothing behind that: a declaration elaborated again that came out as it was moves none of its readers. The certifier is handed the baseline whole and adopts a verdict by the reads its own walk filed ([Cached verdicts](../../documentation/design/soundness/cached-verdicts.md)). Erasure keeps the erased form of a declaration the elaborator kept where every question its erasure put is answered as it was, of the declarations around it and of the erased forms it read a binding in (`curios_erase::ErasedBaseline`).
//!
//! **A declaration lowered again is elaborated again.** Nothing compares two lowerings: an edit that leaves a declaration's meaning alone costs that declaration's elaboration, and what it comes to is compared part by part with what the baseline holds, by whatever read it.

use {
    crate::{
        Closing, CompileError, Judging, Telling, anchors_of, certifier_refusal, compile_unit,
        elaborating, erasure_refusal, globals_after, listened, lowering_refusal, with_broken,
    },
    curios_cert::{CertifiedBaseline, Certifier, Globals, Rechecked, certify_definitions},
    curios_common::{Candidates, SyntaxRegistry},
    curios_core::{Definitions, Entrypoint, Places},
    curios_elab::{
        ElaboratedUnit, Established, Observed, Recompile, Recompiled, elaborate_and_zonk_entry,
        elaborate_and_zonk_unit,
    },
    curios_erase::{ErasedBaseline, Erasures, erase_unit},
    curios_module::{PreparedText, UnitSource, into_core_unit_over},
    curios_tracing::profile,
    curios_unit::{Predecessors, Unit},
};

/// Compile one unit against `predecessors` over `over`'s baseline: lower whole, then elaborate, judge and erase what does not stand, `told` the unit's lowering as soon as it is made, whatever its compile goes on to conclude, and `telling` how far its elaboration has come as it goes and its lowering where it is refused.
///
/// The result is a unit like [`compile_unit`]'s — the same lowering, a core module holding every item in the order a module is stored in, an erased form for each — differing in which items were elaborated, judged and erased now and which were taken from the baseline. An item's erased form is its own, in identities of its own, so one taken from the baseline is the one a whole compile makes.
///
/// **`over.moved` says which predecessors the baseline was not compiled after**, one for each in their order: a unit whose contents changed since, or one the baseline's compile was never handed. What the baseline read of a unit that did not move stands unasked, at every stage; what it read of one that moved is asked again by the digest each stage recorded of the part read (`curios_elab::Foreign`, `curios_erase::AskedItems`, `curios_core::Abroad`). Whoever offers the baseline says which is which, and where it cannot say, every one moved.
///
/// **`over.candidates` is what a cabinet holds of what was made before**: a declaration's elaboration by what it was lowered to, and an item's erasure and verdict by the item. Each is taken from a record there where every part it read stands (`curios_elab::Candidating`, `curios_erase::ErasedUnit::complete`, `curios_cert::certify_definitions_over`).
pub fn compile_unit_over(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    source: &UnitSource<'_>,
    over: Over<'_>,
    told: &dyn Fn(&PreparedText),
    telling: Telling<'_>,
) -> Result<Unit, CompileError> {
    profile!("compile_unit_over");
    // A unit read from Curios/Core holds no lowering to lower over, so a program over one is compiled whole.
    let Some(written) = over.baseline.text() else {
        return compile_unit(judging, predecessors, syntax, source, told, telling);
    };
    let lowered = into_core_unit_over(
        source,
        &predecessors.text(),
        syntax,
        written,
        over.moved.iter().all(|moved| !moved),
    )
    .map_err(|error| CompileError::Failure(vec![error.report()]))?;
    told(&lowered);

    compile_lowered_over(judging, predecessors, syntax, lowered, over, None, telling)
        .map(|(unit, _)| unit)
}

/// What a unit is compiled over: its baseline, which predecessors the baseline was not compiled after, and what a cabinet holds of declarations elaborated before ([`compile_unit_over`]).
#[derive(Clone, Copy)]
pub struct Over<'a> {
    pub baseline: &'a Unit,
    pub moved: &'a [bool],
    pub candidates: Option<&'a dyn Candidates>,
}

/// [`compile_unit_over`] from the unit's lowering on, which was made over `baseline`'s: elaborate, judge and erase what does not stand. With `closing`, the unit is a program's declarations and the term that closes the program is elaborated in their walk and handed back beside the unit ([`Closing`]).
pub fn compile_lowered_over(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    syntax: &SyntaxRegistry,
    lowered: PreparedText,
    Over {
        baseline,
        moved,
        candidates,
    }: Over<'_>,
    closing: Option<Closing<'_>>,
    Telling {
        walked: listening,
        mut refused,
    }: Telling<'_>,
) -> Result<(Unit, Option<Entrypoint>), CompileError> {
    let cores = predecessors.cores();
    let (tail, mut elaborated) = match closing {
        Some(Closing { tail, elaborated }) => (Some(tail), Some(elaborated)),
        None => (None, None),
    };

    // A mount says how every name of the unit is spelled, so a unit whose mounts moved keeps nothing.
    let relowered = match baseline.mounts() == lowered.mounts() {
        true => lowered
            .lowered_anew()
            .expect("a unit lowered over its baseline")
            .clone(),
        false => lowered.declarations().names().copied().collect(),
    };
    let dropped = lowered
        .dropped()
        .expect("a unit lowered over its baseline")
        .clone();

    // The baseline is the scope's last layer, answering for each declaration from where the walk keeps it.
    let fixed = predecessors.fixed();
    let established = Established::placed(&predecessors.placed())
        .fixed(&fixed)
        .after(moved)
        .keeping(
            baseline.core(),
            baseline.places(),
            baseline.classifications(),
        );
    let recompile = Recompile {
        baseline: baseline.core(),
        places: baseline.places(),
        traces: baseline.traces(),
        readers: baseline.readers(),
        minted: baseline
            .text()
            .expect("a baseline is a unit a program wrote")
            .minted(),
        declarations: lowered.declarations(),
        relowered: &relowered,
        dropped: &dropped,
        candidates,
    };
    let (walked, mut observed) = elaborating(judging, syntax, &lowered, predecessors, |context| {
        listened(context, listening);
        match tail {
            Some(tail) => elaborate_and_zonk_entry(
                context,
                &established,
                Some(recompile),
                lowered.core(),
                lowered.mounts(),
                lowered.minted(),
                tail,
            ),
            None => elaborate_and_zonk_unit(
                context,
                &established,
                Some(recompile),
                lowered.core(),
                lowered.mounts(),
                lowered.minted(),
            )
            .map(|elaborated| (elaborated, None)),
        }
    });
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
            definitions: core,
            traces,
            recompiled,
        },
        entry,
    ) = walked.map_err(|error| refuse(&lowered, &observed, error))?;
    let Recompiled {
        places,
        readers,
        made,
    } = recompiled.expect("a unit elaborated over a baseline holds what its walk made of it");
    if let (Some(elaborated), Some(entry)) = (&mut elaborated, &entry) {
        elaborated(&core, entry);
    }

    // Where the module holds each name: its baseline's with what elaboration changed placed again, or made now where its items were put in order anew.
    let places = places.unwrap_or_else(|| Places::of(&core));
    // The certifier is told nothing of what was kept: it is handed the baseline whole and decides which of its verdicts stand, so its record covers every declaration of the new text and none it dropped. The unit is erased through the certifier that judged it.
    let globals = globals_after(predecessors, moved);
    let (rechecked, mut certifier) = recheck_over(
        &core,
        &places,
        judging,
        &globals,
        Over {
            baseline,
            moved,
            candidates,
        },
        syntax,
    );
    // The unit is the module the certifier stated, so every mark it carries is the walk's own.
    let core = match rechecked {
        Rechecked::Accepted(accepted) => *accepted,
        Rechecked::Refused(verdicts) => {
            let refusal = certifier_refusal(
                &verdicts[0],
                &core,
                &predecessors.lexicons(),
                &anchors_of(&lowered, predecessors),
                syntax,
            );
            // What elaboration established stands, the certifier's verdict on it being the refusal.
            observed.elaborated = Some((core, traces));
            return Err(refuse(&lowered, &observed, refusal));
        }
    };

    // Erasure decides what it keeps by its own record: an erased form stands where the elaborator kept its declaration and everything its erasure read digests as it did.
    let scope_places = predecessors.places();
    let certifications = predecessors.certifications();
    let erased = predecessors.erased();
    let anf = erase_unit(
        &mut certifier,
        Erasures::of(&cores, &scope_places, &certifications, &erased)
            .fixed(&fixed)
            .after(moved),
        &core,
        Some(ErasedBaseline {
            core: baseline.core(),
            places: baseline.places(),
            certification: baseline.certification(),
            erased: baseline.erased(),
            made: &made,
            dropped: &dropped,
            now: &places,
            recorded: core.certification(),
            candidates,
        }),
    )
    .map_err(|error| {
        let refusal = erasure_refusal(
            &error,
            core.as_definitions(),
            &predecessors.lexicons(),
            &lowered,
            predecessors,
            syntax,
        );
        let erasing = Observed {
            elaborated: Some((core.as_definitions().clone(), traces.clone())),
            ..observed.clone()
        };

        refuse(&lowered, &erasing, refusal)
    })?;

    Ok((
        Unit::new(lowered, core, anf, traces, &observed)
            .reading(readers)
            .placing(Some(places)),
        entry,
    ))
}

/// The walk a unit compiled over `baseline` is put to, with the walk's own certifier: the walk is handed `globals`, the units in scope as its environment, and the baseline's module and record whole, and adopts each of the baseline's verdicts that still stands, by the reads its own walk filed (`curios_cert::Baseline`).
///
/// Nothing here says which declarations are kept. A declaration elaborated again that came out as the baseline holds it, reading nothing that moved, is adopted like one never touched, and one the elaborator kept is judged where what the certifier's own walk read for it has changed: the verdicts that are filed rest on the certifier's record, and on one claim of the fold's, which of these `predecessors` are the units `baseline` was compiled after, `moved` naming the others ([`Cache::baseline`](crate::Cache::baseline)).
pub fn recheck_over<'s>(
    definitions: &Definitions,
    places: &'s Places,
    judging: &Judging,
    globals: &'s Globals<'s>,
    Over {
        baseline,
        candidates,
        ..
    }: Over<'s>,
    syntax: &SyntaxRegistry,
) -> (Rechecked<Definitions>, Certifier<'s>) {
    certify_definitions(
        definitions,
        judging.budget,
        judging.hearing(syntax),
        globals,
        Some(CertifiedBaseline {
            baseline: baseline.filed(),
            places,
            candidates,
        }),
        *syntax,
    )
}

/// Complete what the certifier recorded of `unit`'s judgments where no filing has (`curios_cert::complete`): what a cabinet asks before it files the unit, so a later walk at its address finds each verdict by the item it judged, by what the certifier alone computed.
pub fn complete_records(unit: &Unit) {
    curios_cert::complete(unit.filed());
}
