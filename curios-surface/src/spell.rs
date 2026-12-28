//! Resolution in reverse: the name a reader writes to reach a declaration from where they stand.
//!
//! It is `curios-module`'s resolver run backwards, and stands here, a crate below it, because the translation back to the tree spells every global through it. Every spelling [`spell`] gives is one the lowering resolves to that declaration from the reader's position, and no shorter one is: a differential over the library puts each to the lowering's own doors (`curios-pipeline`'s `spelling_tests`), so a door resolution gains or loses is one this file is held to.

use {
    crate::{Spellings, WritablePath},
    curios_common::Qualifier,
    std::collections::BTreeSet,
};

/// The shortest spelling that resolves to `global` for a reader in module `island`, written inside `owner` (the entrypoint's final term when `None`): its bare label or a path through a child module, where the reader's own module declares the way there; an import in scope there, as it was written; a path through a module in scope there, from the label it was imported under down; or an absolute path whose audience includes the reader — a module an export shows carrying its public members to the export's path, as resolution walks into them. `None` when the reader can reach it by none of those — a name only a refusal shows, spelled faithfully by the caller.
pub fn spell(
    spellings: &Spellings,
    island: &Qualifier,
    owner: Option<&curios_core::Global>,
    global: &curios_core::Global,
) -> Option<String> {
    spellings_reaching(spellings, island, owner, global)
        .into_iter()
        .next()
}

/// What stands in the module of a type ([`in_module_of`]), each declaration once and in their order: what the units in scope declare, each finished before the reader's own unit is judged, apart from what that unit does.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct InModule {
    pub scope: Vec<curios_core::Global>,
    pub own: Vec<curios_core::Global>,
}

impl InModule {
    /// Every declaration that stands there, the reader's own after the others.
    pub fn declarations(&self) -> impl Iterator<Item = curios_core::Global> {
        self.scope.iter().chain(&self.own).copied()
    }

    /// Those of its declarations that `keep` keeps.
    pub fn kept(&self, keep: impl Fn(&curios_core::Global) -> bool) -> Self {
        let [scope, own] = [&self.scope, &self.own]
            .map(|declared| declared.iter().filter(|name| keep(name)).copied().collect());

        Self { scope, own }
    }
}

/// What stands in the module of `type_`, by the paths `spellings` lists: in the module that declares the type, in each that exports it under the module's own name, as `/std/Nat` exports `/sys/Nat/Nat`, and under the type itself, where its constructors stand, of the modules the reader's unit may name. A reader writes the type and what is in that module by one word, `Nat` and `Nat/to_str`, `Set` and `Set/to_list`, whichever file the module takes it from. Whoever may write it.
pub fn in_module_of(spellings: &Spellings, type_: &curios_core::Global) -> InModule {
    let modules = spellings
        .units
        .iter()
        .filter_map(|unit| unit.paths.get(type_))
        .flat_map(|paths| paths.iter())
        .filter(|written| {
            let closed = &spellings.closed;

            !closed.iter().any(|closed| written.path.is_within(closed))
        })
        .flat_map(|written| {
            let declared = curios_core::Global::Authored(written.path) == *type_;
            let segments = written.path.segments();
            let module = segments
                .split_last()
                .filter(|(label, module)| declared || module.last() == Some(*label))
                .map(|(_, module)| module);

            module.into_iter().chain(declared.then_some(segments))
        })
        .collect::<BTreeSet<_>>();

    let standing = spellings
        .units
        .iter()
        .flat_map(|unit| unit.paths.iter())
        .filter(|(global, paths)| {
            let mut stands = paths.iter().filter_map(|written| {
                let (_, module) = written.path.segments().split_last()?;

                Some(modules.contains(module))
            });

            *global != type_ && stands.any(|stands| stands)
        })
        .map(|(global, _)| *global)
        .collect::<BTreeSet<_>>();
    // A unit gives a path of its own to what it exports of another's as well: it declares what it gives the path it is known by.
    let declares = |global: &curios_core::Global| {
        let mut own = spellings.units.iter().filter(|unit| unit.own);

        own.any(|unit| {
            unit.paths.get(global).is_some_and(|paths| {
                paths
                    .iter()
                    .any(|written| curios_core::Global::Authored(written.path) == *global)
            })
        })
    };
    let (own, scope) = standing.into_iter().partition(declares);

    InModule { scope, own }
}

/// Every spelling [`spell`] chooses among, shortest first, of two equally short the one it takes first: what a reader standing where a local hides a spelling's head chooses among past it.
pub fn spellings_reaching(
    spellings: &Spellings,
    island: &Qualifier,
    owner: Option<&curios_core::Global>,
    global: &curios_core::Global,
) -> Vec<String> {
    let sees = |written: &WritablePath| written.audience.iter().any(|root| island.is_within(root));
    let declared = spellings
        .units
        .iter()
        .flat_map(|unit| {
            let paths = unit
                .paths
                .get(global)
                .into_iter()
                .flat_map(|paths| paths.iter());

            paths.map(move |written| (written.clone(), unit.own))
        })
        .filter(|(written, _)| sees(written))
        .collect::<Vec<_>>();
    // A module an export shows carries its public members, as resolution walks into them: a path under an exported module has its counterpart under the export's path, which the export's audience may write.
    let carried = spellings
        .units
        .iter()
        .flat_map(|unit| unit.modules.iter().map(move |export| (export, unit.own)))
        .flat_map(|(export, own)| {
            declared
                .iter()
                .filter(move |(written, _)| {
                    written.path.is_within(&export.module) && written.path != export.module
                })
                .map(move |(written, _)| {
                    let below = &written.path.segments()[export.module.segments().len()..];
                    let path = below
                        .iter()
                        .fold(export.at.path, |path, label| path.with(label));

                    (
                        WritablePath {
                            path,
                            audience: export.at.audience.clone(),
                        },
                        own,
                    )
                })
        })
        .filter(|(written, _)| sees(written))
        .collect::<Vec<_>>();
    let seen = declared.into_iter().chain(carried).collect::<Vec<_>>();
    // Through a module a `use` brought into scope: its label, then the path from that module down. A head an import put in scope is vetted where the `use` is written and nowhere after, so a path under a prefix the reader may not name is written this way and no other.
    let through = spellings
        .imports
        .modules_at(owner)
        .flat_map(|(module, label)| {
            seen.iter()
                .filter(move |(written, _)| {
                    written.path.is_within(module) && written.path != *module
                })
                .map(move |(written, _)| {
                    let below = &written.path.segments()[module.segments().len()..];

                    format!("{label}/{}", below.join("/"))
                })
        })
        .collect::<Vec<_>>();
    let mut reachable = seen
        .into_iter()
        .filter(|(written, _)| {
            !spellings
                .closed
                .iter()
                .any(|prefix| written.path.is_within(prefix))
        })
        .collect::<Vec<_>>();
    // A declaration's own path, then each path it is exported at, by path, whichever unit gives it: a reader takes the first of two spellings equally short.
    reachable.sort_by_key(|(written, _)| {
        (
            curios_core::Global::Authored(written.path) != *global,
            written.path,
        )
    });

    let mut candidates = Vec::new();
    for (written, own) in reachable {
        // A path the reader's own module re-exports a declaration at is bound from the `use` that makes it, as every `use` is: for a reader standing at a declaration, the imports in scope there give that name below the `use`, and nothing gives it above. The entrypoint's final term stands below every `use`.
        let exported_here = owner.is_some()
            && written.path.without_last() == *island
            && curios_core::Global::Authored(written.path) != *global;
        if own && !exported_here && written.path.is_within(island) && written.path != *island {
            candidates.push(written.path.segments()[island.segments().len()..].join("/"));
        }
        candidates.push(written.path.join());
    }
    candidates.extend(
        spellings
            .imports
            .in_scope_at(owner)
            .filter(|imported| imported.global == *global)
            .map(|imported| imported.spelling()),
    );
    candidates.extend(through);

    candidates.sort_by_key(|spelling| (spelling.split('/').count(), spelling.len()));
    candidates
}
