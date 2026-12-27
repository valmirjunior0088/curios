//! What the standard library's suites and the bench's measurements of it compile it over, the library read as `curios_prelude_build::std_source` reads it: the edits measured, a module's declarations, and the library compiled whole, over a baseline, and from a floor of its binder counters.

use {
    crate::*,
    curios_common::Candidates,
    curios_core::{Build, DEFAULT_BUDGET, Definitions, Global},
    curios_elab::{
        Context, ElaboratedUnit, Error, Established, Recompile, elaborate_and_zonk_unit,
    },
    curios_module::{PreparedText, SYNTAX, UnitSource, into_core_unit},
    curios_surface::{Minted, Mints},
    curios_unit::{Predecessors, Unit},
    std::{collections::BTreeSet, rc::Rc},
};

/// One edit the census measures: what it is, the file it touches, and the text it leaves there.
pub struct Edit {
    pub label: &'static str,
    pub file: &'static str,
    pub edit: fn(&str) -> String,
}

/// The two edits the standard library is measured over: `leaf`, a declaration added to `/std/Nat`, which nothing reads, and `hub`, the body of `/std/Bool/not` respelled, which most of the library reaches.
pub fn edits() -> [Edit; 2] {
    [
        Edit {
            label: "leaf",
            file: "Nat.crs",
            edit: |text| format!("{text}\npub let _census_probe(a: Nat) -> Nat =>\n    a;\n"),
        },
        Edit {
            label: "hub",
            file: "Bool.crs",
            edit: |text| {
                let body = "match b | true => false | false => true end;";
                assert!(text.contains(body), "`/std/Bool/not` is written `{body}`");

                text.replacen(
                    body,
                    "match b | true => false | false => match b | true => false | false => true end end;",
                    1,
                )
            },
        },
    ]
}

/// The names of each declaration of `definitions`, in item order: each item's, a family's constructors among its own.
pub fn declarations<T: Build>(definitions: &Definitions<T>) -> Vec<BTreeSet<Global>> {
    definitions
        .items
        .iter()
        .map(|item| item.declared_names().into_iter().collect())
        .collect()
}

/// `source`, the standard library as it stands or with an edit in it, compiled whole, as its build compiles it: judged as `judging` states, after `predecessors`, nothing told.
pub fn compiled_whole(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    source: &UnitSource<'_>,
) -> Result<Unit, CompileError> {
    compile_unit(
        judging,
        predecessors,
        &SYNTAX,
        source,
        None,
        &|_| {},
        Telling::default(),
    )
}

/// `source`, the standard library with an edit in it, compiled over `baseline`, its unit before the edit, as the product's cache compiles a unit no record agrees with: judged as `judging` states, after `predecessors`, whose one unit has not moved since the baseline was compiled, offered `candidates`, what a cabinet holds of declarations elaborated before, and nothing told.
pub fn recompiled_over(
    judging: &Judging,
    predecessors: Predecessors<'_>,
    source: &UnitSource<'_>,
    baseline: &Unit,
    candidates: Option<&dyn Candidates>,
) -> Result<Unit, CompileError> {
    compile_unit(
        judging,
        predecessors,
        &SYNTAX,
        source,
        Some(Over {
            baseline,
            moved: &[false],
            candidates,
        }),
        &|_| {},
        Telling::default(),
    )
}

/// `source` lowered once over `predecessors` and elaborated with each declaration's binders counted from `floor` above what its lowering minted: the elaborated module, which no floor may move, since an order the elaborator puts atoms in reads an identity by its age and never by its value. Each declaration's elaboration counts its binders from above its lowering's count, so a count raised starts every binder elaboration opens that much higher, the order among them kept.
pub fn elaborated_above(
    source: &UnitSource<'_>,
    predecessors: Predecessors<'_>,
    floor: u64,
) -> Definitions {
    let lowered =
        into_core_unit(source, &predecessors.text(), &SYNTAX, None).expect("the unit lowers");
    let mut raised = Minted::default();
    for (name, mints) in lowered.minted().each() {
        let mints = Mints {
            binders: mints.binders + floor,
            ..mints.clone()
        };
        raised.declare(&Rc::new(mints), [*name]);
    }
    raised.entry = Mints {
        binders: lowered.minted().entry.binders + floor,
        ..lowered.minted().entry.clone()
    };
    let minted = Rc::new(raised);

    let placed = predecessors.placed();
    let fixed = predecessors.fixed();
    let established = Established::placed(&placed).fixed(&fixed);
    let mut context = Context::new(DEFAULT_BUDGET, SYNTAX);
    context.set_imports(lowered.imports().clone());
    elaborate_and_zonk_unit(
        &mut context,
        &established,
        None,
        lowered.core(),
        lowered.mounts(),
        &minted,
    )
    .map(|elaborated| elaborated.definitions)
    .expect("the unit elaborates")
}

/// `lowered`, the library's sources lowered over the archived unit `std`, elaborated over it: every name of `relowered` is offered to the walk as one the lowering made anew, and the walk keeps each declaration whose reads stand.
pub fn elaborated_over(
    predecessors: Predecessors<'_>,
    std: &Unit,
    lowered: &PreparedText,
    relowered: &BTreeSet<Global>,
) -> Result<ElaboratedUnit, Error> {
    let established = Established::placed(&predecessors.placed()).keeping(
        std.core(),
        std.places(),
        std.classifications(),
        &vec![false; predecessors.units().len()],
    );
    let mut context = Context::new(DEFAULT_BUDGET, SYNTAX);
    context.set_imports(lowered.imports().clone());
    context.set_broken(lowered.broken().names(), lowered.broken().witnesses());
    // A unit lowered whole drops what the archived unit's lowering declares and it does not.
    let dropped = lowered.dropped().cloned().unwrap_or_else(|| {
        let items = &std
            .text()
            .expect("a program's unit holds its lowering")
            .core()
            .items;
        items
            .places()
            .flat_map(|place| items.names(place))
            .filter(|name| lowered.declared_as(name).is_none())
            .collect()
    });

    elaborate_and_zonk_unit(
        &mut context,
        &established,
        Some(Recompile {
            baseline: std.core(),
            places: std.places(),
            traces: std.traces(),
            readers: std.readers(),
            minted: std
                .text()
                .expect("the prelude is a unit a program wrote")
                .minted(),
            declarations: lowered.declarations(),
            relowered,
            dropped: &dropped,
            candidates: None,
        }),
        lowered.core(),
        lowered.mounts(),
        lowered.minted(),
    )
}
