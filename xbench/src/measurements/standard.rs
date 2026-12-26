//! What the standard library's build does as it is built again: a recompile's census of what each edit reads, the images a build divides the library into, a replay's census, the library elaborated with every table cleared, and the slots a family's declarations take.

use {
    super::Heaviest,
    crate::{Measure, phase, read},
    curios_anf::FieldShape,
    curios_common::{Qualifier, digest},
    curios_core::{
        Certification, DEFAULT_BUDGET, DefinitionKind, Definitions, Global, Item, Sharing,
    },
    curios_elab::{Context, Established, Traces, elaborate_and_zonk_unit},
    curios_erase::ErasedUnit,
    curios_module::{Overlay, PreparedText, SYNTAX, UnitSource, into_core_unit},
    curios_pipeline::{Judging, test_support::*},
    curios_prelude::with_prelude,
    curios_prelude_build::{std_directory, std_source},
    curios_unit::{Pack, Predecessors, Unit, apart_parts, halves, packed, test_support::*},
    std::{
        collections::{BTreeMap, BTreeSet},
        fs,
        num::NonZero,
        sync::atomic::{AtomicUsize, Ordering},
        thread,
    },
};

/// What a question about the standard library costs after an edit to one declaration: how many names are lowered again and how many elaborated again, and the time each phase takes, for a leaf and for a hub. `cargo xbench measure std_recompile_census` takes it: for each edit, `<edit>/names`, `/lowered again` and `/elaborated again`, and `/lower`, `/elaborate` and `/recompile`, each phase's time, the last lowering, elaborating, judging and erasing.
pub fn std_recompile_census() {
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
            let unit = UnitSource::mounted(&source);

            let lowering = phase(&[], || {
                into_core_unit(
                    &unit,
                    &predecessors.text(),
                    &SYNTAX,
                    Some((
                        std.text().expect("a program's unit holds its lowering"),
                        true,
                    )),
                )
                .expect("the edited library lowers")
            });
            lowering.read(&format!("{label}/lower"), None);
            let lowered = lowering.answer;
            let relowered = lowered
                .lowered_anew()
                .expect("lowered over a baseline")
                .clone();
            let elaboration = phase(&[], || {
                elaborated_over(predecessors, std, &lowered, &relowered).unwrap_or_else(|error| {
                    panic!("the edited library elaborates: {}", error.faithful(&SYNTAX))
                })
            });
            elaboration.read(&format!("{label}/elaborate"), None);
            let elaborated = elaboration.answer;
            phase(&[], || {
                recompiled_over(&Judging::default(), predecessors, &unit, std, None)
                    .expect("the edited library recompiles")
            })
            .read(&format!("{label}/recompile"), None);

            let names = lowered
                .core()
                .items
                .iter()
                .flat_map(Item::declared_names)
                .count();
            for (figure, count) in [
                ("names", names),
                ("lowered again", relowered.len()),
                (
                    "elaborated again",
                    elaborated
                        .recompiled
                        .map_or(0, |recompiled| recompiled.made.len()),
                ),
            ] {
                read(
                    &format!("{label}/{figure}"),
                    Measure::Count,
                    None,
                    count as u64,
                );
            }
        }
    });
}

/// How the standard library's stored unit divides between its parts: the bytes of each archived alone, and how long each takes to restore out of them. What only a recompile of the unit reads is its baseline half, and the rest is what every compilation after the unit restores. `cargo xbench measure std_image_division` takes it: each part's `<part>/bytes` and, where it is restored alone, five readings of `<part>/restore`, a part named under the whole it is of; `structures/…`, the structures the module conses into in one table and item by item; and five readings of each of a filing's steps, `a filing's steps/<step>`.
pub fn std_image_division() {
    with_prelude(|prelude| {
        let [_, std] = prelude else {
            panic!("the prelude has two roots")
        };
        let sized = |part: &str, length: usize| {
            read(
                &format!("{part}/bytes"),
                Measure::Count,
                None,
                length as u64,
            );
        };
        // Five restorations of `$bytes` as a `$type`, each a reading of `$part`'s restore.
        macro_rules! restored {
            ($part:expr, $type:ty, $bytes:expr) => {{
                for _ in 0..5 {
                    phase(&[], || {
                        curios_archive::from_bytes::<$type>($bytes).expect("a part restores")
                    })
                    .read(concat!($part, "/restore"), None);
                }
            }};
        }
        // What `$definitions`' items are of it: archived as it holds them, and each alone, which stores a structure two of them share once for each.
        macro_rules! items {
            ($name:expr, $definitions:expr) => {{
                let definitions: &Definitions = $definitions;
                let whole = curios_archive::to_bytes(&definitions.items.to_vec())
                    .expect("a module's items serialize");
                let alone = definitions
                    .items
                    .iter()
                    .map(|item| {
                        curios_archive::to_bytes(item)
                            .expect("an item serializes")
                            .len()
                    })
                    .sum::<usize>();
                sized($name, whole.len());
                sized(concat!($name, ", each archived alone"), alone);
            }};
        }
        macro_rules! part {
            ($name:expr, $type:ty, $value:expr) => {{
                let encoded = curios_archive::to_bytes($value).expect("a part serializes");
                sized($name, encoded.len());
                restored!($name, $type, &encoded);
            }};
        }

        let stored = std.stored().expect("the library's unit serializes");
        let (unit, apart) = halves(stored.index()).expect("a unit's index");
        let [apart, _, _]: [curios_archive::Bytes; 3] =
            curios_archive::parted(&curios_archive::Bytes::from(apart.to_vec()))
                .and_then(|parts| parts.try_into().ok())
                .expect("what a certified unit stores apart");
        let reads = reads_filed(std.certification().recorded())
            .expect("the certifier's reads serialize")
            .len();
        let records =
            lowering_stored(std.text().expect("a program's unit holds its lowering")).len();
        let anchors = {
            let held = std
                .text()
                .expect("a program's unit holds its lowering")
                .anchors();
            curios_archive::to_bytes(held)
                .expect("the anchors serialize")
                .len()
                + held
                    .blobs(&|_| true)
                    .expect("the anchors serialize")
                    .iter()
                    .map(|blob| blob.bytes.as_slice().len())
                    .sum::<usize>()
        };
        let imports = {
            let held = std
                .text()
                .expect("a program's unit holds its lowering")
                .imports();
            curios_archive::to_bytes(held)
                .expect("the import scopes serialize")
                .len()
                + held
                    .blobs(&|_| true)
                    .expect("the import scopes serialize")
                    .iter()
                    .map(|blob| blob.bytes.as_slice().len())
                    .sum::<usize>()
        };
        let minted = {
            let held = std
                .text()
                .expect("a program's unit holds its lowering")
                .minted();
            held.table()
                .expect("what the lowering minted serializes")
                .len()
                + held
                    .blobs(&|_| true)
                    .expect("what the lowering minted serializes")
                    .iter()
                    .map(|blob| blob.bytes.as_slice().len())
                    .sum::<usize>()
        };
        let [lowered, forms, ..] = apart_parts(&apart)
            .expect("what a unit stores apart")
            .map(|part| part.as_slice().len());
        // Each lowered item, then each erased form, is a blob stored alone, and the elaborated items are the members of one run.
        let blobs = stored
            .blobs(|_| true)
            .expect("the library's blobs serialize");
        let alone = |range: std::ops::Range<usize>| {
            blobs[range]
                .iter()
                .map(|blob| blob.bytes.as_slice().len())
                .sum::<usize>()
        };
        let (lowered, forms) = (lowered / 32, forms / 32);
        let module = blobs[lowered + forms..]
            .first()
            .map_or(0, |member| member.bytes.as_slice().len());
        let (lowered, forms) = (alone(0..lowered), alone(lowered..lowered + forms));
        let asked = traces_stored(std.traces()).len();
        let erasures = asked_stored(
            std.erased()
                .recorded()
                .get()
                .expect("erasure's half restores"),
        )
        .len();

        // Every blob once, a run its members share counted once.
        let blobs_held = blobs
            .iter()
            .map(|blob| {
                let bytes = blob.bytes.as_slice();
                ((bytes.as_ptr(), bytes.len()), bytes.len())
            })
            .collect::<BTreeMap<_, _>>()
            .values()
            .sum::<usize>();
        sized("the index", stored.index().len());
        sized("its blobs", blobs_held);
        sized("what a successor restores", unit.len());
        restored!("what a successor restores", Unit, unit);
        part!(
            "what a successor restores/the lowering's state",
            PreparedText,
            std.text().expect("a program's unit holds its lowering")
        );
        let consed = std.core().shared(&Sharing::new());
        part!(
            "what a successor restores/the elaborated module, consed",
            Definitions,
            &consed
        );
        items!(
            "what a successor restores/the elaborated module, consed/its items",
            &consed
        );
        part!(
            "what a successor restores/its erased forms' index",
            ErasedUnit,
            std.erased()
        );
        part!(
            "what a successor restores/the certifier's record",
            Certification,
            std.certification()
        );

        sized(
            "what a reader of a declaration restores",
            lowered + forms + module,
        );
        sized(
            "what a reader of a declaration restores/its lowered items, each stored alone",
            lowered,
        );
        sized(
            "what a reader of a declaration restores/its erased forms, each stored alone",
            forms,
        );
        sized(
            "what a reader of a declaration restores/its elaborated items, one run read by item",
            module,
        );
        sized("what a report restores", anchors);
        sized(
            "what a report restores/where its declarations lie, each source's texts alone",
            anchors,
        );
        sized(
            "what a recompile alone restores",
            imports + minted + records + asked + erasures + reads,
        );
        sized("what a recompile alone restores/its import scopes", imports);
        sized(
            "what a recompile alone restores/what its lowering minted",
            minted,
        );
        sized(
            "what a recompile alone restores/what its verdicts stand on",
            reads,
        );
        sized(
            "what a recompile alone restores/the lowering's records and scans",
            records,
        );
        sized(
            "what a recompile alone restores/what its declarations asked",
            asked,
        );
        sized(
            "what a recompile alone restores/what its erasures asked",
            erasures,
        );

        let together = Sharing::new();
        std.core().shared(&together);
        let alone = std
            .core()
            .items
            .iter()
            .map(|item| {
                let sharing = Sharing::new();
                let definitions = Definitions {
                    items: vec![item.clone()].into(),
                };
                definitions.shared(&sharing);

                sharing.structures()
            })
            .sum::<usize>();
        read(
            "structures/the module consed in one table",
            Measure::Count,
            None,
            together.structures() as u64,
        );
        read(
            "structures/each item in its own",
            Measure::Count,
            None,
            alone as u64,
        );

        // Five runs of `$step`, each a reading of `a filing's steps/$name`.
        macro_rules! timed {
            ($name:expr, $step:expr) => {{
                for _ in 0..5 {
                    phase(&[], || $step).read(concat!("a filing's steps/", $name), None);
                }
            }};
        }
        timed!(
            "consing the elaborated module",
            std.core().shared(&Sharing::new())
        );
        timed!(
            "serializing the elaborated module alone",
            curios_archive::to_bytes(&consed).expect("a module serializes")
        );
        timed!(
            "indexing the unit, its items named alone",
            std.stored().expect("a unit serializes")
        );
        timed!(
            "serializing its blobs, one run consed",
            stored.blobs(|_| true).expect("a unit's blobs serialize")
        );
        timed!("digesting the index", digest(stored.index()));
        let pack =
            Pack::read(curios_archive::Bytes::from(packed(&blobs))).expect("a unit's blobs pack");
        timed!(
            "restoring the unit",
            Unit::restored(stored.index(), |digest| pack.get(digest)).expect("a unit restores")
        );
    });
}

/// What differs between the items of `whole` declaring `names` and `replayed`'s, each beside the traces its elaboration filed, each as the name and the part that differs.
fn differences(
    (whole, whole_traces): (&Definitions, &Traces),
    (replayed, replayed_traces): (&Definitions, &Traces),
    names: &BTreeSet<Global>,
) -> Vec<String> {
    let first = |item: &Item| item.declared_names().first().copied();
    let mut differences = Vec::new();
    for item in &whole.items {
        if !item
            .declared_names()
            .iter()
            .all(|name| names.contains(name))
        {
            continue;
        }
        let Some(other) = replayed
            .items
            .iter()
            .find(|other| first(other) == first(item))
        else {
            differences.push(format!("{}: no item", item.describe()));
            continue;
        };
        for ((name, scheme, stated), (_, other_scheme, other_stated)) in
            item.schemes().into_iter().zip(other.schemes())
        {
            let mut parts = Vec::new();
            if scheme != other_scheme {
                parts.push(format!(
                    "{} universe parameters for {}",
                    other_scheme.parameter_count, scheme.parameter_count
                ));
            }
            // A definition states a type and a body, and a `foreign` a type alone.
            for (place, part) in ["its type", "its body"].into_iter().enumerate() {
                if stated.get(place) != other_stated.get(place) {
                    parts.push(part.to_string());
                }
            }
            let totality = |traces: &Traces| {
                traces
                    .classified(&name)
                    .and_then(|classified| classified.totality)
            };
            if totality(whole_traces) != totality(replayed_traces) {
                parts.push("its totality".to_string());
            }
            if !parts.is_empty() {
                differences.push(format!("{}: {}", name.faithful(), parts.join(", ")));
            }
        }
    }
    for name in names {
        if whole.induct_decls().get(name) != replayed.induct_decls().get(name)
            || whole.struct_decls().get(name) != replayed.struct_decls().get(name)
            || whole.concepts().get(name) != replayed.concepts().get(name)
        {
            differences.push(format!("{}: its registry entry", name.faithful()));
        }
    }

    differences
}

/// How many unrelated definitions the replay elaborates ahead of a declaration, one pass each.
const PADDINGS: [usize; 2] = [0, 1];

/// What each declaration of the standard library elaborates to where it alone is elaborated again: the library as its sources lower it, compiled over the archived unit with every declaration but one offered as kept, so the walk elaborates that one and keeps the others by their traces. The declaration is compared with what the archive holds for it, and so is its record, what it asked and what elaboration concluded of it, the places it settled among them; what else the walk elaborated again is counted. And again with unrelated authored definitions elaborated beside it, which nothing it reads distinguishes. A declaration is a function of what it reads exactly when none is refused or differs (`documentation/design/compilation/a-declaration-is-a-function-of-what-it-reads.md`); one filed otherwise, or that elaborates others again, is reuse a recompile over the archive loses: an answer that follows what has elaborated, a part judged moved that came out alike, or the questions and the order of places a replay's shared terms lead it to. A sit recompiles the library once for each of its declarations at each padding, so the declarations are split among a worker a core. `cargo xbench measure std_replay_census` takes it: for each padding, `beside <padding>/declarations`, and a figure of one for each declaration of `beside <padding>/refused/<declaration>`, `/differing/<declaration>` and `/filed otherwise/<declaration>`, with `/others/<declaration>` the names the walk elaborated again beyond those it was handed; how a declaration differs, or why it is refused, is written to standard error beside them.
pub fn std_replay_census() {
    // A declaration's replay is elaborated in identities and a state of its own, so a worker a core, each restoring the prelude and lowering the library for itself, takes the next replay none has taken, and their readings are printed in declaration order once every worker has answered.
    let workers = thread::available_parallelism().map_or(1, NonZero::get);
    let next = AtomicUsize::new(0);
    let next = &next;
    let answers = thread::scope(|scope| {
        let handles = (0..workers)
            .map(|_| scope.spawn(move || replays(next)))
            .collect::<Vec<_>>();
        handles
            .into_iter()
            .map(|handle| handle.join().expect("a worker replays its share"))
            .collect::<Vec<_>>()
    });
    let declarations = answers[0].declarations;
    let mut replays = answers
        .into_iter()
        .flat_map(|share| share.replays)
        .collect::<Vec<_>>();
    replays.sort_by_key(|replay| (replay.padding, replay.place));

    for (at, padding) in PADDINGS.into_iter().enumerate() {
        read(
            &format!("beside {padding}/declarations"),
            Measure::Count,
            None,
            declarations as u64,
        );
        for replay in replays.iter().filter(|replay| replay.padding == at) {
            for (name, value) in &replay.figures {
                read(name, Measure::Count, None, *value);
            }
            for said in &replay.said {
                eprintln!("{said}");
            }
        }
    }
}

/// What one declaration's replay read at one padding.
struct Replay {
    /// The padding's place in [`PADDINGS`].
    pub padding: usize,
    /// The declaration's place among the library's.
    pub place: usize,
    /// Its figures, each a name and a count.
    pub figures: Vec<(String, u64)>,
    /// What it says on standard error of how it differs or why it is refused.
    pub said: Vec<String>,
}

/// What one worker replayed: the replays it took, and how many declarations the library holds.
struct Share {
    pub declarations: usize,
    pub replays: Vec<Replay>,
}

/// The replays a worker takes from `next`, the place of the next none has taken among every declaration at every padding, until none is left; a worker that draws the costly declarations leaves the rest to the others, so none waits on it idle.
fn replays(next: &AtomicUsize) -> Share {
    with_prelude(|prelude| {
        let [sys, std] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let predecessors = Predecessors::over(&roots);
        let source = std_source();
        let unit = UnitSource::mounted(&source);
        let lowered =
            into_core_unit(&unit, &predecessors.text(), &SYNTAX, None).expect("the library lowers");
        let (whole, lowered_core) = (std.core(), lowered.core());

        let position = lowered_core
            .items
            .iter()
            .enumerate()
            .flat_map(|(index, item)| {
                item.declared_names()
                    .into_iter()
                    .map(move |name| (name, index))
            })
            .collect::<BTreeMap<_, _>>();

        let declarations = declarations(lowered_core);
        let mut replays = Vec::new();
        loop {
            let taken = next.fetch_add(1, Ordering::Relaxed);
            let (at, place) = (taken / declarations.len(), taken % declarations.len());
            let Some(padding) = PADDINGS.get(at).copied() else {
                break;
            };
            let names = &declarations[place];
            let beside = format!("beside {padding}");
            let first = names
                .iter()
                .filter_map(|name| position.get(name))
                .min()
                .copied()
                .expect("a declaration declares a lowered name");
            let own = &lowered_core.items[first];
            let written = own.declared_names()[0];
            let mut again = names.clone();
            let reach = own.reaches();
            again.extend(
                lowered_core
                    .items
                    .iter()
                    .take(first)
                    .rev()
                    .filter_map(|item| match item {
                        Item::Let(definition)
                            if matches!(definition.kind, DefinitionKind::Authored)
                                && !reach.contains(&definition.name) =>
                        {
                            Some(definition.name)
                        }
                        _ => None,
                    })
                    .take(padding),
            );

            // The name its record is filed under: how a diagnostic names an item is shared by every witness of one module.
            let declaration = written.faithful().to_string();
            let mut replay = Replay {
                padding: at,
                place,
                figures: Vec::new(),
                said: Vec::new(),
            };
            match elaborated_over(predecessors, std, &lowered, &again) {
                Err(error) => {
                    replay
                        .figures
                        .push((format!("{beside}/refused/{declaration}"), 1));
                    let refusal = error.faithful(&SYNTAX).to_string().replace('\n', " | ");
                    replay.said.push(format!(
                        "{beside}: {declaration} is refused: {}",
                        refusal.chars().take(600).collect::<String>()
                    ));
                }
                Ok(replayed) => {
                    let differences = differences(
                        (whole, std.traces()),
                        (&replayed.definitions, &replayed.traces),
                        names,
                    );
                    if !differences.is_empty() {
                        replay
                            .figures
                            .push((format!("{beside}/differing/{declaration}"), 1));
                    }
                    for difference in differences {
                        replay.said.push(format!("{beside}: {difference}"));
                    }
                    // A record is what its declaration asked and what elaboration concluded of it, the places it settled among them; neither the archive's nor the replay's is completed, so each is named by its run alone.
                    let filed = |traces: &Traces| {
                        traces
                            .held(&written)
                            .map(|held| held.digest(&written).expect("a record serializes"))
                    };
                    if filed(&replayed.traces) != filed(std.traces()) {
                        replay
                            .figures
                            .push((format!("{beside}/filed otherwise/{declaration}"), 1));
                    }
                    // What the walk elaborated again beyond what it was handed: a declaration that asked a part which came out another way.
                    let others = replayed
                        .recompiled
                        .as_ref()
                        .map_or(0, |recompiled| recompiled.made.difference(&again).count());
                    if others != 0 {
                        replay
                            .figures
                            .push((format!("{beside}/others/{declaration}"), others as u64));
                    }
                }
            }
            replays.push(replay);
        }

        Share {
            declarations: declarations.len(),
            replays,
        }
    })
}

/// Whether the standard library elaborates to one module however long its tables keep an answer, and what keeping one saves its heaviest judgment: its tree lowered once and elaborated with every table cleared at every boundary ([`Context::wholesale`]), under no budget, since what clearing costs is no part of the claim, and with each answer kept for as long as what it read stands, under the default budget. The two modules are compared by value, and a sitting stops where they differ, naming the items that do: a module that moves is an answer kept past something it read (`documentation/design/soundness/a-reduction-step-costs-what-it-builds.md`). So a record filed is a library that elaborated alike both ways.
///
/// # How to take it
///
/// `cargo xbench measure std_memo_census` takes it: `items`, how many the two modules hold, and `kept/heaviest judgment` and `cleared/heaviest judgment`, the units the heaviest single judgment of each elaboration spent, the first what the default budget is set against.
///
/// # Its records
///
/// `cargo xbench report std_memo_census` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn std_memo_census() {
    with_prelude(|prelude| {
        let [sys, _] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let predecessors = Predecessors::over(&roots);
        let source = std_source();
        let unit = UnitSource::mounted(&source).seeing(vec![Qualifier::from(["sys"])]);
        let lowered =
            into_core_unit(&unit, &predecessors.text(), &SYNTAX, None).expect("the library lowers");
        let placed = predecessors.placed();
        let fixed = predecessors.fixed();
        let established = Established::placed(&placed).fixed(&fixed);
        let (cleared, cleared_heaviest) =
            elaborated_whole(Context::wholesale(u64::MAX, SYNTAX), &established, &lowered);
        let (kept, kept_heaviest) =
            elaborated_whole(Context::new(DEFAULT_BUDGET, SYNTAX), &established, &lowered);

        let differing = cleared
            .items
            .iter()
            .zip(kept.items.iter())
            .filter(|(one, other)| one != other)
            .map(|(one, _)| one.describe())
            .collect::<Vec<_>>();
        assert!(
            cleared == kept,
            "keeping an answer moves the module of {} items, in {differing:?}",
            cleared.items.len()
        );

        read("items", Measure::Count, None, kept.items.len() as u64);
        read(
            "kept/heaviest judgment",
            Measure::Count,
            None,
            kept_heaviest,
        );
        read(
            "cleared/heaviest judgment",
            Measure::Count,
            None,
            cleared_heaviest,
        );
    });
}

/// `lowered`, the library's lowering, elaborated whole in `context` over `established`, a phase: its module, and the units the heaviest judgment of the elaboration spent, the largest the elaborator sampled at a declaration's close.
fn elaborated_whole<'s>(
    mut context: Context<'s>,
    established: &'s Established<'_>,
    lowered: &PreparedText,
) -> (Definitions, u64) {
    context.set_imports(lowered.imports().clone());
    let elaborating = phase(&[], || {
        elaborate_and_zonk_unit(
            &mut context,
            established,
            None,
            lowered.core(),
            lowered.mounts(),
            lowered.minted(),
        )
        .unwrap_or_else(|error| panic!("the library elaborates: {}", error.faithful(&SYNTAX)))
        .definitions
    });
    let heaviest =
        Heaviest::of(&elaborating.profile, "curios_elab").map_or(0, |heaviest| heaviest.units);

    (elaborating.answer, heaviest)
}

/// The family-slot probe: what typing a tagged family's reference fields would cost, family by family, over every family the prelude's units declare.
///
/// Every other recorded shape is typed by explication, and each is strictly additive: the same width, fewer instructions, and for a list a deleted test of its shape and for a closure a deleted `is_subtype` libcall. A tagged family's reference fields are the exception on both counts. Slots are grouped by carrier, so a family-typed slot cannot share the uniform range, and a family whose constructors disagree widens to gain one; and what the widening buys is the cheap kind of cast, an exact compare against a final type. So the question is where to type them, and the criterion is exact: a family widens or it does not. This reports the split, each family read off the item that declares it (`curios_erase::test_support::declared_families`), so the rule admitting the free ones is held to the library's own families and not to those one program reaches.
///
/// # How to run it
///
/// `cargo xbench measure family_slot_probe` takes it: `families declared` and `families holding a family-typed field`, `free/families` and `free/slots typed`, `paid/families`, `paid/slots typed` and `paid/width`, and for each family holding one, `<family>/slots uniform`, `/slots typed`, `/typed slots uniform`, `/typed slots typed` and `/paid`, one where typing its reference slots widens it.
///
/// # Its records
///
/// `cargo xbench report family_slot_probe` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn family_slot_probe() {
    with_prelude(|prelude| {
        let families = prelude
            .iter()
            .flat_map(|unit| curios_erase::test_support::declared_families(unit.erased()))
            .collect::<Vec<_>>();
        let named = families
            .iter()
            .map(|family| (family.name.as_str(), family))
            .collect::<BTreeMap<_, _>>();

        // Whether a value of the family is always the row struct. An immediate family's bare constructor rides the i31, or for a `Nat` or an `Int` the boxed magnitude, so no heap type names its population and a slot can never be declared at it. A family no unit of the prelude declares is judged by nothing, and a slot at it stays untyped.
        let always_a_row = |name: &str| -> bool {
            let Some(family) = named.get(name) else {
                return false;
            };
            let bare = family
                .constructors
                .iter()
                .filter(|fields| {
                    matches!(fields.as_slice(), [field] if matches!(field.shape, FieldShape::Immediate | FieldShape::Number))
                })
                .count();

            family.constructors.len() < 2 || bare != 1
        };

        // The carrier a field occupies, mirroring explication's own rule. `family_typed` is the question this probe asks: a family-typed reference field is the one shape whose typing can cost width.
        let class = |field: &curios_erase::test_support::ErasedField,
                     family_typed: bool|
         -> Option<String> {
            match field.shape {
                FieldShape::Immediate => Some("nat".into()),
                FieldShape::Flt => Some("flt".into()),
                FieldShape::List => Some("list".into()),
                FieldShape::Closure(arity) => Some(format!("closure/{arity}")),
                FieldShape::Product(schema) => Some(format!("product/{schema}")),
                FieldShape::Family(_) => field
                    .family
                    .as_deref()
                    .filter(|name| family_typed && always_a_row(name))
                    .map(|name| format!("family/{name}")),
                FieldShape::Number | FieldShape::Bytes | FieldShape::Opaque => None,
            }
        };

        // The classed layout's width and typed-slot count for one family's constructor rows.
        let layout = |rows: &[Vec<curios_erase::test_support::ErasedField>],
                      family_typed: bool|
         -> (usize, usize) {
            let mut classed = BTreeMap::<String, usize>::new();
            let mut opaque_slots = 0;
            for row in rows {
                let mut counts = BTreeMap::<String, usize>::new();
                let mut opaque = 0;
                for field in row {
                    match class(field, family_typed) {
                        Some(name) => *counts.entry(name).or_default() += 1,
                        None => opaque += 1,
                    }
                }
                for (name, count) in counts {
                    let slot = classed.entry(name).or_default();
                    *slot = (*slot).max(count);
                }
                opaque_slots = opaque_slots.max(opaque);
            }
            let typed: usize = classed.values().sum();

            (1 + typed + opaque_slots, typed)
        };

        let (mut free_families, mut paid_families) = (0, 0);
        let (mut free_slots, mut paid_slots, mut paid_width) = (0, 0, 0);

        for family in &families {
            let rows = &family.constructors;
            // Collapsed and immediate encodings do not lay a tag out, so they are not what this asks about.
            if rows.len() < 2 || !always_a_row(&family.name) {
                continue;
            }
            if !rows
                .iter()
                .flatten()
                .any(|field| matches!(field.shape, FieldShape::Family(_)))
            {
                continue;
            }

            let (uniform_width, uniform_typed) = layout(rows, false);
            let (typed_width, typed_typed) = layout(rows, true);
            let gain = typed_typed - uniform_typed;
            let free = typed_width == uniform_width;
            match free {
                true => {
                    free_families += 1;
                    free_slots += gain;
                }
                false => {
                    paid_families += 1;
                    paid_slots += gain;
                    paid_width += typed_width - uniform_width;
                }
            }
            for (figure, count) in [
                ("slots uniform", uniform_width),
                ("slots typed", typed_width),
                ("typed slots uniform", uniform_typed),
                ("typed slots typed", typed_typed),
                ("paid", usize::from(!free)),
            ] {
                read(
                    &format!("{}/{figure}", family.name),
                    Measure::Count,
                    None,
                    count as u64,
                );
            }
        }

        for (figure, count) in [
            ("families declared", families.len()),
            (
                "families holding a family-typed field",
                free_families + paid_families,
            ),
            ("free/families", free_families),
            ("free/slots typed", free_slots),
            ("paid/families", paid_families),
            ("paid/slots typed", paid_slots),
            ("paid/width", paid_width),
        ] {
            read(figure, Measure::Count, None, count as u64);
        }
    });
}
