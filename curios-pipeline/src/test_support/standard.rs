//! What the standard library's suites and the bench's measurements of it compile it over, the library read as `curios_prelude_build::std_source` reads it: the edits measured, a module's declarations, the library compiled whole, over a baseline, and from a floor of its binder counters, and what differs of a declaration elaborated again.

use {
    crate::*,
    curios_common::Candidates,
    curios_core::{Build, DEFAULT_BUDGET, Declarations, Global, Item},
    curios_elab::{
        Context, ElaboratedUnit, Error, Established, Recompile, Traces, elaborate_and_zonk_unit,
    },
    curios_lower::{PreparedText, UnitSource, into_core_unit},
    curios_surface::{Minted, Mints, SYNTAX},
    curios_unit::{Predecessors, Unit},
    std::{collections::BTreeSet, rc::Rc},
};

/// One edit the census measures: what it is, the file it touches, and the text it leaves there.
pub struct Edit {
    pub label: &'static str,
    pub file: &'static str,
    pub edit: fn(&str) -> String,
}

/// The two edits the standard library is measured over: `leaf`, a declaration added to `/std/Nat`, which nothing reads, and `hub`, the body of `/std/Bool/not` respelled as a function applied to its argument, which stays another term and which most of the library reaches.
pub fn edits() -> [Edit; 2] {
    [
        Edit {
            label: "leaf",
            file: "Nat.crs",
            edit: |text| format!("{text}\npub def _census_probe(a: Nat) -> Nat =>\n    a;\n"),
        },
        Edit {
            label: "hub",
            file: "Bool.crs",
            edit: |text| {
                let body = "match b | true => false | false => true end;";
                assert!(text.contains(body), "`/std/Bool/not` is written `{body}`");

                text.replacen(
                    body,
                    "((c: Bool) => match c | true => false | false => true end)(b);",
                    1,
                )
            },
        },
    ]
}

/// The names of each declaration of `declarations`, in item order: each item's, a family's constructors among its own.
pub fn declarations<T: Build>(declarations: &Declarations<T>) -> Vec<BTreeSet<Global>> {
    declarations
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
) -> Declarations {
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
    .map(|elaborated| elaborated.declarations)
    .expect("the unit elaborates")
}

/// How long the elaborator's tables keep an answer while a unit is elaborated ([`elaborated_over`]).
#[derive(Debug, Clone, Copy)]
pub enum Tables {
    /// For as long as what it read stands, as the compiler keeps it.
    Kept,
    /// Past no boundary, so it is asked again ([`Context::wholesale`]).
    Cleared,
}

impl Tables {
    /// A context whose tables keep an answer so, each declaration at the default budget.
    fn context<'s>(self) -> Context<'s> {
        match self {
            Self::Kept => Context::new(DEFAULT_BUDGET, SYNTAX),
            Self::Cleared => Context::wholesale(DEFAULT_BUDGET, SYNTAX),
        }
    }
}

/// `lowered`, the library's sources lowered over the archived unit `std`, elaborated over it with its `tables` kept so: every name of `relowered` is offered to the walk as one the lowering made anew, and the walk keeps each declaration whose reads stand.
pub fn elaborated_over(
    tables: Tables,
    predecessors: Predecessors<'_>,
    std: &Unit,
    lowered: &PreparedText,
    relowered: &BTreeSet<Global>,
) -> Result<ElaboratedUnit, Error> {
    let established = Established::placed(&predecessors.placed()).keeping(
        std.core(),
        std.places(),
        std.classifications(),
        std.traces(),
        &vec![false; predecessors.units().len()],
    );
    let mut context = tables.context();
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
            lowered_places: lowered.places(),
            relowered,
            dropped: &dropped,
            candidates: None,
        }),
        lowered.core(),
        lowered.mounts(),
        lowered.minted(),
    )
}

/// What differs between the items of `whole` declaring `names` and `replayed`'s, each beside the traces its elaboration filed, each as the name and the part that differs.
pub fn differences(
    (whole, whole_traces): (&Declarations, &Traces),
    (replayed, replayed_traces): (&Declarations, &Traces),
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
