//! Whether the standard library compiles to one unit however it is compiled: whole twice in one process, from two floors of its binder counters, restored out of what it stores, over its archived unit under an edit, with an edit undone over a cabinet's candidates, and with a lemma of the prover's vocabulary made to read a declaration. Each compiles the library whole at least once, minutes a sitting, so a sitting of the bench takes it, and no suite and no step does.

use {
    crate::{Measure, phase, read},
    curios_common::Qualifier,
    curios_elab::DEMAND_TAKEN,
    curios_erase::test_support::*,
    curios_module::UnitSource,
    curios_pipeline::{Judging, complete_records, test_support::*},
    curios_prelude::with_prelude,
    curios_prelude_build::{std_directory, std_source},
    curios_surface::Overlay,
    curios_unit::{Predecessors, Unit},
    std::fs,
};

/// How many helpers the second of the two compiles is given.
const HELPERS: usize = 3;

/// Whether the standard library compiles to one unit: its tree compiled whole twice in one process, by the walk alone and then with helpers, and the two stored units compared byte for byte. The second is known to have taken some of what its helpers finished, without which it would be the first again. A sitting stops where they differ, naming the parts and the items that do: a second unit is the fault it is here to name, a record vouching for the bytes each unit its own could have read contained (`curios-unit/README.md`). So a record filed is a library that compiled to one unit twice.
///
/// # How to take it
///
/// `cargo xbench measure std_unit_reproduction` takes it: `items`, how many the unit holds.
///
/// # Its records
///
/// `cargo xbench report std_unit_reproduction` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn std_unit_reproduction() {
    with_prelude(|prelude| {
        let [sys, _] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let predecessors = Predecessors::over(&roots);
        let compiled = |helpers| {
            let source = std_source();
            let unit = UnitSource::mounted(&source).seeing(vec![Qualifier::from(["sys"])]);

            let judging = Judging {
                helpers,
                ..Judging::default()
            };

            compiled_whole(&judging, predecessors, &unit).expect("the library compiles")
        };
        let first = compiled(0);
        let helped = phase(&[], || compiled(HELPERS));
        assert!(
            helped
                .profile
                .samples
                .iter()
                .any(|sample| sample.name == DEMAND_TAKEN),
            "the walk took none of what its helpers finished"
        );
        let second = helped.answer;

        macro_rules! stored {
            ($value:expr) => {
                curios_archive::to_bytes($value)
                    .expect("a stored part serializes")
                    .to_vec()
            };
        }
        let mut differing = Vec::new();
        if stored!(first.text().expect("a program's unit holds its lowering"))
            != stored!(second.text().expect("a program's unit holds its lowering"))
        {
            differing.push("the text stage's part".to_string());
        }
        if stored!(first.erased()) != stored!(second.erased()) {
            differing.push("the erased forms".to_string());
        }
        if stored!(first.certification()) != stored!(second.certification()) {
            differing.push("the certifier's record".to_string());
        }
        if traces_stored(first.traces()) != traces_stored(second.traces()) {
            differing.push("what its declarations asked".to_string());
        }
        let erasures = |unit: &Unit| {
            asked_stored(
                unit.erased()
                    .recorded()
                    .get()
                    .expect("what erasing a unit read restores"),
            )
        };
        if erasures(&first) != erasures(&second) {
            differing.push("what its erasures asked".to_string());
        }
        for (one, other) in first.core().items.iter().zip(&second.core().items) {
            if stored!(one) != stored!(other) {
                differing.push(one.describe());
            }
        }

        assert!(
            first.stored().expect("a unit serializes").index()
                == second.stored().expect("a unit serializes").index()
                && stored!(&first) == stored!(&second),
            "two compilations of the standard library's {} items store two units, differing in {differing:?}",
            first.core().items.len()
        );

        read(
            "items",
            Measure::Count,
            None,
            first.core().items.len() as u64,
        );
    });
}

/// Whether the standard library elaborates to one module however far its declarations' binder counters had run: its tree lowered once and elaborated with every declaration's binders counted from its lowering's count and from a thousand above it ([`elaborated_above`]), the two modules compared by value. A sitting stops where they differ, naming the items that do: a module that moves is an order the elaborator puts atoms in reading an identity by its value. So a record filed is a library that elaborated alike from both floors.
///
/// # How to take it
///
/// `cargo xbench measure std_identity_census` takes it: `items`, how many the two modules hold.
///
/// # Its records
///
/// `cargo xbench report std_identity_census` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn std_identity_census() {
    with_prelude(|prelude| {
        let [sys, _] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let source = std_source();
        let unit = UnitSource::mounted(&source).seeing(vec![Qualifier::from(["sys"])]);
        let elaborated = |floor| elaborated_above(&unit, Predecessors::over(&roots), floor);
        let (first, second) = (elaborated(0), elaborated(1_000));

        let differing = first
            .items
            .iter()
            .zip(second.items.iter())
            .filter(|(one, other)| one != other)
            .map(|(one, _)| one.describe())
            .collect::<Vec<_>>();
        assert!(
            first == second,
            "two floors elaborate two modules of {} items, differing in {differing:?}",
            first.items.len()
        );

        read("items", Measure::Count, None, first.items.len() as u64);
    });
}

/// Whether every part of the standard library digests alike held in hand and restored from a cabinet: what a unit compiled over the library records of a read, of its own or of another unit, is asked again by its digest, and a unit restored is read alike only where the two agree ([`part_digests`]); and so does what the certifier completes each judgment's record with, its own digest of each part read ([`complete_records`]). A sitting stops where a part or a judgment digests otherwise restored, naming it. So a record filed is a library whose every part digests alike both ways.
///
/// # How to take it
///
/// `cargo xbench measure std_part_digest_census` takes it: `parts`, how many parts, bindings and forms the unit digests, and `judgments`, how many records its certifier filed.
///
/// # Its records
///
/// `cargo xbench report std_part_digest_census` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn std_part_digest_census() {
    with_prelude(|prelude| {
        let [sys, _] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let source = std_source();
        let unit = UnitSource::mounted(&source).seeing(vec![Qualifier::from(["sys"])]);
        let held = compiled_whole(&Judging::default(), Predecessors::over(&roots), &unit)
            .expect("the library compiles");
        let stored = restored(&held);
        let digests = |unit: &Unit| {
            part_digests(
                unit.core(),
                unit.places(),
                unit.certification(),
                unit.erased(),
            )
        };
        let (now, then) = (digests(&held), digests(&stored));

        let differing = now
            .iter()
            .zip(&then)
            .filter(|(now, then)| now != then)
            .map(|((question, _), _)| format!("{question:?}"))
            .collect::<Vec<_>>();
        // The certifier's own digests: each record completed over the unit held in hand and over the one restored, which was stored before either was completed.
        complete_records(&held);
        complete_records(&stored);
        let judgments = |unit: &Unit| {
            unit.certification()
                .records()
                .map(|(name, record)| (*name, record.made().cloned()))
                .collect::<Vec<_>>()
        };
        let (judged_now, judged_then) = (judgments(&held), judgments(&stored));
        let moved = judged_now
            .iter()
            .zip(&judged_then)
            .filter(|(now, then)| now != then)
            .map(|((name, _), _)| *name)
            .collect::<Vec<_>>();
        assert_eq!(now.len(), then.len(), "the two hold the same parts");
        assert!(
            differing.is_empty(),
            "a part digests otherwise restored: {differing:?}"
        );
        assert_eq!(
            judged_now.len(),
            judged_then.len(),
            "the two record the same judgments"
        );
        assert!(
            moved.is_empty(),
            "a judgment's reads digest otherwise restored: {moved:?}"
        );

        read("parts", Measure::Count, None, now.len() as u64);
        read("judgments", Measure::Count, None, judged_now.len() as u64);
    });
}

/// Read what `incremental` is stored otherwise than `whole` in ([`stored_apart`]), each figure named after `prefix`: `records`, how many declarations' records `whole` holds, and where the two are not filed as one unit, a figure of one for each part they store differently, `stored otherwise/<part>`, their index among them, and for each declaration whose record they name apart, `named apart/<declaration>`.
fn read_apart(prefix: &str, whole: &Unit, incremental: &Unit) {
    let apart = stored_apart(whole, incremental);
    read(
        &format!("{prefix}records"),
        Measure::Count,
        None,
        whole.traces().declarations().count() as u64,
    );
    let Some(apart) = apart else {
        return;
    };

    let parts = ["its index"]
        .into_iter()
        .chain(apart.parts)
        .map(|part| format!("stored otherwise/{part}"));
    let records = apart
        .records
        .iter()
        .map(|record| format!("named apart/{}", record.faithful()));
    for member in parts.chain(records) {
        read(&format!("{prefix}{member}"), Measure::Count, None, 1);
    }
}

/// What the standard library compiled over a baseline stores otherwise than compiled whole: for a leaf edit and for a hub ([`edits`]), its edited tree compiled whole and over the archived unit, the two compared as each is stored ([`stored_apart`]). The two are one unit where a compile over a baseline is the compile it stands for (`documentation/design/compilation/a-stored-unit-is-a-baseline-for-an-item-level-recompile.md`); what a sitting reads apart is where it is not, so a record holds the parts and the declarations that differed, and none where the two are filed alike.
///
/// # How to take it
///
/// `cargo xbench measure std_recompile_reproduction` takes it: for each edit, `<edit>/records`, how many declarations' records the unit compiled whole holds, and where the two are filed apart a figure of one for each part they store differently, `<edit>/stored otherwise/<part>`, their index among them, and for each declaration whose record they name apart, `<edit>/named apart/<declaration>`.
///
/// # Its records
///
/// `cargo xbench report std_recompile_reproduction` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn std_recompile_reproduction() {
    let directory = std_directory();

    with_prelude(|prelude| {
        let [sys, std] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let predecessors = Predecessors::over(&roots);

        for Edit { label, file, edit } in edits() {
            let path = directory.join(file);
            let text = edit(&fs::read_to_string(&path).expect("an authored source"));
            let source = std_source().with_overlay(Overlay::of([(path, text)]));
            let unit = UnitSource::mounted(&source).seeing(vec![Qualifier::from(["sys"])]);

            let whole = compiled_whole(&Judging::default(), predecessors, &unit)
                .expect("the edited library compiles");
            let over = recompiled_over(&Judging::default(), predecessors, &unit, std, None)
                .expect("the edited library recompiles");

            read_apart(&format!("{label}/"), &whole, &over);
        }
    });
}

/// What the standard library, an edit to it undone, takes again from what a cabinet filed of it before: for a leaf edit and for a hub ([`edits`]), the library compiled whole and filed, the edit compiled over it and filed, and the library's own tree compiled over the edit with the cabinet's candidates ([`Filings`]). An edit undone is the first unit again, every verdict it holds one a filing completed and none judged again (`documentation/design/compilation/a-compile-costs-what-it-reads.md`); what a sitting reads is where it is not, the declarations judged again and what the unit stores otherwise than the first ([`stored_apart`]), and none where the undoing takes every declaration from the cabinet.
///
/// # How to take it
///
/// `cargo xbench measure std_undo_reproduction` takes it: for each edit, `<edit>/records`, how many declarations' records the first unit holds, a figure of one for each declaration judged again, `<edit>/judged again/<declaration>`, and where the two are filed apart one for each part they store differently, `<edit>/stored otherwise/<part>`, their index among them, and for each declaration whose record they name apart, `<edit>/named apart/<declaration>`.
///
/// # Its records
///
/// `cargo xbench report std_undo_reproduction` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn std_undo_reproduction() {
    let directory = std_directory();

    with_prelude(|prelude| {
        let [sys, _] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let predecessors = Predecessors::over(&roots);
        let source = std_source();
        let first = UnitSource::mounted(&source).seeing(vec![Qualifier::from(["sys"])]);
        let original = compiled_whole(&Judging::default(), predecessors, &first)
            .expect("the library compiles");

        for Edit { label, file, edit } in edits() {
            let mut cabinet = Filings::default();
            cabinet.file(&original);
            let path = directory.join(file);
            let text = edit(&fs::read_to_string(&path).expect("an authored source"));
            let edited = std_source().with_overlay(Overlay::of([(path, text)]));
            let unit = UnitSource::mounted(&edited).seeing(vec![Qualifier::from(["sys"])]);
            let edited = recompiled_over(&Judging::default(), predecessors, &unit, &original, None)
                .expect("the edited library recompiles");
            cabinet.file(&edited);

            let undone = recompiled_over(
                &Judging::default(),
                predecessors,
                &first,
                &edited,
                Some(&cabinet),
            )
            .expect("the library recompiles over the edit");

            // Read before the two are compared, which completes every record as a filing does.
            let judged = undone
                .certification()
                .records()
                .filter(|(_, record)| !record.completed())
                .map(|(name, _)| *name)
                .collect::<Vec<_>>();
            read_apart(&format!("{label}/"), &original, &undone);
            for name in judged {
                read(
                    &format!("{label}/judged again/{}", name.faithful()),
                    Measure::Count,
                    None,
                    1,
                );
            }
        }
    });
}

/// Whether a declaration the prover's vocabulary comes to read is elaborated again with no lemma of the library on offer, as a whole compile elaborates it. `/std/Eq/sym`, a lemma of the vocabulary, is made to name `/std/Str/At/skip`, whose proofs the prover writes: compiled whole, `skip` is then asked for before the lemmas are offered. Compiled over the archive, `skip`'s text stands and its trace says the lemmas were on offer, so the walk elaborates it again where it now stands. The two compiles answer alike: with one stored unit, or with the same reports. A sitting stops where one compiles the library and the other refuses it, or where the two refuse it in other words; where both compile it, it reads what they store apart ([`stored_apart`]).
///
/// # How to take it
///
/// `cargo xbench measure std_vocabulary_reach_reproduction` takes it: `refused`, one where both compiles refuse the edited library and nought where both compile it, and where they compile it, `records`, how many declarations' records the unit compiled whole holds, and where the two are filed apart a figure of one for each part they store differently, `stored otherwise/<part>`, their index among them, and for each declaration whose record they name apart, `named apart/<declaration>`.
///
/// # Its records
///
/// `cargo xbench report std_vocabulary_reach_reproduction` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn std_vocabulary_reach_reproduction() {
    let directory = std_directory();

    with_prelude(|prelude| {
        let [sys, std] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let predecessors = Predecessors::over(&roots);
        let path = directory.join("Eq.crs");
        let written = fs::read_to_string(&path).expect("an authored source");
        let text = written.replacen(
            "    let refl() = p;",
            "    let _ = /std/Str/At/skip;\n    let refl() = p;",
            1,
        );
        assert_ne!(text, written, "the lemma is written as the edit expects");
        let source = std_source().with_overlay(Overlay::of([(path, text)]));
        let unit = UnitSource::mounted(&source).seeing(vec![Qualifier::from(["sys"])]);

        let whole = compiled_whole(&Judging::default(), predecessors, &unit);
        // Read for the library's package, as the product offers the archived root: the texts a lowering over it keeps lie in the package's own files, so a report of one names the file a whole compile's does.
        let baseline = (*std).clone().read_for(unit.packages());
        let over = recompiled_over(&Judging::default(), predecessors, &unit, &baseline, None);

        match (whole, over) {
            (Ok(whole), Ok(over)) => {
                read("refused", Measure::Count, None, 0);
                read_apart("", &whole, &over);
            }
            (Err(whole), Err(over)) => {
                let (whole, over) = (String::from(whole), String::from(over));
                assert_eq!(
                    whole, over,
                    "a compile over the archive refuses the library in other words than a whole compile"
                );
                read("refused", Measure::Count, None, 1);
            }
            (whole, over) => panic!(
                "a whole compile {} and a compile over the archive {}",
                if whole.is_ok() {
                    "compiles"
                } else {
                    "is refused"
                },
                if over.is_ok() {
                    "compiles"
                } else {
                    "is refused"
                },
            ),
        }
    });
}
