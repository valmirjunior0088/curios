//! The cabinet's tool: what a project's manifests pin, brought into the cabinet through the one way a delivery comes in ([`deliver_tree`], [`deliver_module`]) and held to the row that pins it.
//!
//! A delivery `curate` asks for is filed under the digest it has once its pin accepts it; what is `curate`'s own is the walk that finds what is pinned, and the judgment, handed to the delivery and made before anything is filed or a tree's files are written, that what arrived is what the row says it must be.

#[cfg(test)]
mod tests;

use {
    crate::{
        Address, Cabinet, Delivered, Delivering, Dependency, FileHash, Foreign, Governing,
        MANIFEST, Manifest, Module, Refused, Row, Snapshot, Subject, Target, TreeHash, TreePin,
        deliver_module, deliver_tree, order, published,
    },
    curios_common::{Code, Report},
    std::{collections::BTreeSet, fmt, path::PathBuf},
};

/// The schemes a delivered package's row may name a repository by: each asks a network.
const REPOSITORIES: [&str; 4] = ["https", "http", "ssh", "git"];

/// The schemes it may name a module by, which the transports of one ask a network by.
const MODULES: [&str; 2] = ["https", "http"];

/// One package to bring into the cabinet: which one, where from, and the snapshot that decides what to accept.
///
/// The transport sits here rather than in [`Snapshot`] because only a fetch needs it. What two dependents must agree on is the snapshot alone, so a mirror and its origin are one acquisition's worth of difference and no conflict at all.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Acquisition {
    pub name: String,
    pub url: Address,
    pub snapshot: Snapshot,
    /// The row that pins it, in the manifest of the first package the walk met writing it: where a refusal of the fetch stands.
    pub written: Row,
    /// Who writes that row, which says how a refusal of the fetch is mended.
    pub keeper: Keeper,
}

/// Who writes a row that pins a delivery, which is what says how a refusal of the delivery is mended: by the command that writes the row, or by nobody's command.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum Keeper {
    /// A package of the project's own, whose rows `curios pin` writes.
    Pin,
    /// The governing umbrella's `[catalog]`, written in its manifest by hand: `pin` writes no catalog row.
    Catalog,
    /// The delivered package of this name, whose manifest its publisher writes: no command run in the consumer reaches it.
    Publisher(String),
}

impl Keeper {
    /// `refused`, mended as this keeper mends its row: by `command`, the one that writes it, or by nobody's command, said why.
    fn mend(&self, refused: Refused, command: impl FnOnce() -> String) -> Refused {
        match self {
            Self::Pin => refused.trying(command()),
            Self::Catalog => {
                refused.stating("a catalog row is written in the umbrella's manifest by hand")
            }
            Self::Publisher(package) => refused.stating(published(package)),
        }
    }

    /// What is said beside [`Keeper::mend`]'s words where a row's `hash` was taken at another `rev` than its own, or does not say at which: which of the two lines shown is to be copied, or where a row nobody here writes is mended.
    fn half_edited(&self, refused: Refused) -> Refused {
        match self {
            Self::Pin => refused,
            Self::Catalog => refused.stating("its `hash` is what was obtained"),
            Self::Publisher(package) => refused.stating(format_args!(
                "only another `rev` of `{package}` can state it"
            )),
        }
    }

    /// Hold the row `stated`, this keeper's, which pins `name` at `snapshot`, to the `rev` its `hash` was taken at, with nothing fetched: refused where it was taken at another or does not say at which.
    pub fn holds(
        &self,
        name: &str,
        Snapshot { rev, hash }: &Snapshot,
        stated: &Row,
    ) -> Result<(), Box<Report>> {
        let Err(said) = hash.held_to(rev) else {
            return Ok(());
        };
        let refused = self.mend(
            Refused::saying(said).stating(format_args!("`{name}` is fetched at `{rev}`")),
            || format!("curios pin dependency {name} --refresh"),
        );

        Err(stated.refuse_at(
            "hash",
            match self {
                // What a hand is to write there is what `curate` obtains.
                Self::Catalog => refused.trying("curios curate"),
                Self::Pin => refused,
                Self::Publisher(_) => self.half_edited(refused),
            },
        ))
    }
}

impl Acquisition {
    /// What the delivered tree must hash to, which is also where it is filed.
    fn hash(&self) -> &TreeHash {
        self.snapshot.hash.tree()
    }
}

impl fmt::Display for Acquisition {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            formatter,
            "{} from {} at {}",
            self.name, self.url, self.snapshot.rev
        )
    }
}

/// One foreign module to bring into the cabinet: the row that named it, the package that declared that row, the target whose table names it, and what the delivery must hash to.
///
/// A module reveals nothing further — it is a file, not a tree with a manifest — so these are gathered and fetched after the package fixed point rather than inside it.
#[derive(Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct ModuleAcquisition {
    /// The package whose manifest declared the row, for a refusal to name.
    pub package: String,
    /// The row's own name, which is what a report and `curios pin --refresh` call it.
    pub name: String,
    /// The target whose table names it, which `curios pin --target` names too.
    pub target: Target,
    pub url: Address,
    pub hash: FileHash,
    /// The row's table of that target, in its package's manifest: where a refusal of the fetch stands.
    pub written: Row,
    /// Who writes that row, which says how a refusal of the fetch is mended.
    pub keeper: Keeper,
}

impl fmt::Display for ModuleAcquisition {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            formatter,
            "{} of {} from {}",
            self.name, self.package, self.url
        )
    }
}

/// Everything one `curate` brought in: the trees, then the modules those trees' manifests named.
#[derive(Debug, Default)]
pub struct Curated {
    pub packages: Vec<Acquisition>,
    pub modules: Vec<ModuleAcquisition>,
}

impl Curated {
    /// Whether the cabinet already held everything the manifests reference, which is what a second `curate` over an unchanged project finds.
    pub fn is_empty(&self) -> bool {
        self.packages.is_empty() && self.modules.is_empty()
    }
}

/// One fetch of a `curate`, as whoever narrates it is told: what is about to be fetched, that its transport delivered it, and that it was held to its pin and placed. A fetch that stops says nothing more: its error is `curate`'s, and how far it had come says whether the transport failed or what it brought was refused.
pub enum Fetch<'a> {
    /// A package's tree is about to be fetched.
    Package(&'a Acquisition),
    /// A foreign module is about to be fetched.
    Module(&'a ModuleAcquisition),
    /// The transport delivered what was just announced, which nothing has judged yet.
    Arrived,
    /// What arrived is what was pinned, and is in the cabinet.
    Placed,
}

/// Bring every snapshot the governing package reaches into the cabinet, and then every foreign module the manifests now readable name, `told` of each fetch as it goes.
///
/// Iterated to a fixed point rather than walked once, because a dependency's own dependencies cannot be read until it is there: each round materializes what the manifests currently reachable declare, and the next round sees further. A round that finds nothing absent is the end of it.
///
/// Modules come after, in one pass. A fetched module is a file and declares nothing, so it can reveal no further rows — which is what lets this be a pass rather than another fixed point.
pub fn curate(
    governing: &Governing,
    mut told: impl FnMut(Fetch<'_>),
) -> Result<Curated, Box<Report>> {
    let cabinet = &governing.cabinet;
    let mut curated = Curated::default();

    // The module set converges with the trees: each round reads further manifests, so the round that fetches nothing new is also the one whose module set is complete.
    let named = loop {
        let reachable = acquisitions(governing)?;
        // Nobody here can write a publisher's row, so what a fetch would obtain for one is of no use to its reader.
        for acquisition in &reachable.packages {
            if matches!(acquisition.keeper, Keeper::Publisher(_)) {
                acquisition.keeper.holds(
                    &acquisition.name,
                    &acquisition.snapshot,
                    &acquisition.written,
                )?;
            }
        }
        let astray = reachable
            .packages
            .iter()
            .find(|Acquisition { snapshot, .. }| snapshot.hash.held_to(&snapshot.rev).is_err())
            .cloned();
        let absent = match astray {
            // Whether or not the cabinet holds the tree its `hash` names, and alone: `accept` takes no delivery for such a row, and what arrives is what the row should state.
            Some(astray) => vec![astray],
            // Two dependents pinning one tree through two mirrors are one acquisition's worth of difference, as `Acquisition` states: the tree is fetched once, and reported once.
            None => chosen(
                reachable
                    .packages
                    .into_iter()
                    .filter(|acquisition| reachable.unheld.contains(acquisition.hash())),
                &REPOSITORIES,
                |acquisition| {
                    let hash = acquisition.hash().clone();

                    (&acquisition.keeper, &acquisition.url, hash)
                },
            ),
        };

        if absent.is_empty() {
            break reachable.fetches;
        }

        for acquisition in &absent {
            asked_of_a_network(
                &acquisition.keeper,
                &acquisition.url,
                &REPOSITORIES,
                &acquisition.written,
                format_args!("the dependency `{}`", acquisition.name),
            )?;
        }
        for acquisition in absent {
            told(Fetch::Package(&acquisition));
            fetch(cabinet, &acquisition, || told(Fetch::Arrived))?;
            told(Fetch::Placed);
            curated.packages.push(acquisition);
        }
    };

    // The walk looks only as far as the manifests that read, and what a graph is refused for is `order`'s to say: asked once nothing is left to fetch, so a manifest the walk passed over is refused here as a compilation refuses it.
    order(governing)?;

    // Content-keyed like a tree, so two packages naming one module fetch it once and every project on the machine shares the entry. One the cabinet does not hold, missing or no longer hashing to its name, is fetched again.
    let absent = chosen(
        named
            .into_iter()
            .filter(|acquisition| cabinet.module(&acquisition.hash).is_err()),
        &MODULES,
        |acquisition| {
            let hash = acquisition.hash.clone();

            (&acquisition.keeper, &acquisition.url, hash)
        },
    );
    for acquisition in &absent {
        asked_of_a_network(
            &acquisition.keeper,
            &acquisition.url,
            &MODULES,
            &acquisition.written,
            format_args!(
                "the foreign module `{}` of `{}`",
                acquisition.name, acquisition.package
            ),
        )?;
    }
    for acquisition in absent {
        told(Fetch::Module(&acquisition));
        fetch_module(cabinet, &acquisition, || told(Fetch::Arrived))?;
        told(Fetch::Placed);
        curated.modules.push(acquisition);
    }

    Ok(curated)
}

/// One of `named` for each hash: a row the project's own manifests state, or else a delivered package's, one asked over one of `schemes` ahead of one that is not, each in its order: `keyed` answers who keeps a row, its address and what it must hash to. So an address a publisher wrote is asked only where the project names none for the same delivery, and one that delivers nothing is mended by a row of the project's own.
fn chosen<A, H: Ord>(
    named: impl IntoIterator<Item = A>,
    schemes: &[&str],
    keyed: impl Fn(&A) -> (&Keeper, &Address, H),
) -> Vec<A> {
    let mut rows = named.into_iter().collect::<Vec<_>>();
    rows.sort_by_key(|row| {
        let (keeper, url, _) = keyed(row);
        let published = matches!(keeper, Keeper::Publisher(_));

        (published, published && !url.asked_over(schemes))
    });
    let mut hashes = BTreeSet::new();
    rows.retain(|row| hashes.insert(keyed(row).2));

    rows
}

/// The dependencies of the governing package whose rows stand in for one a delivered package states: pinned to the same tree, at another address, or where the publisher's may not be asked (`asked_of_a_network`). Such a row is of use with nothing naming its package, being where the tree is fetched from.
pub fn standing_in(governing: &Governing) -> Result<BTreeSet<String>, Box<Report>> {
    let mut published = acquisitions(governing)?.packages;
    published.retain(|row| matches!(row.keeper, Keeper::Publisher(_)));
    let stands_in = |name: &str, row: &Dependency| {
        let row = match row {
            Dependency::Catalog => catalogued(governing, name),
            row => Some(row),
        };

        matches!(row, Some(Dependency::Git { url, hash, .. }) if published.iter().any(|theirs| {
            theirs.hash() == hash.tree()
                && (theirs.url != *url || !theirs.url.asked_over(&REPOSITORIES))
        }))
    };

    Ok(governing
        .package
        .dependencies
        .iter()
        .filter(|(name, row)| stands_in(name, row))
        .map(|(name, _)| name.clone())
        .collect())
}

/// Refuse the row `written`, which fetches `fetched` from `url`, where a delivered package states it and the address is asked over none of `schemes`.
///
/// **A publisher knows nothing of the machine that fetches**, so a file or a device their row names there is one of their consumer's, which no pin of a hash makes theirs to read. The text is judged, and never what `git` makes of it: a mirror the user configured for an address is the user's word.
fn asked_of_a_network(
    keeper: &Keeper,
    url: &Address,
    schemes: &[&str],
    written: &Row,
    fetched: impl fmt::Display,
) -> Result<(), Box<Report>> {
    let Keeper::Publisher(package) = keeper else {
        return Ok(());
    };
    if url.asked_over(schemes) {
        return Ok(());
    }
    let over = schemes
        .iter()
        .map(|scheme| format!("`{scheme}`"))
        .collect::<Vec<_>>()
        .join(", ");

    Err(written.refuse(
        Refused::of("address of no network")
            .stating(format_args!("{fetched} is fetched from `{url}`"))
            .stating(format_args!(
                "`{package}` was delivered, and what its rows name is fetched over a network alone, by one of {over}"
            ))
            .stating("any other address names a place on the machine that fetches, which a publisher cannot know")
            .stating("a row of this project's own with the same `hash` is fetched in its place"),
    ))
}

/// What one walk of a graph's manifests found.
#[derive(Default)]
struct Reachable {
    /// The trees to bring in.
    packages: BTreeSet<Acquisition>,
    /// Those of them the cabinet does not hold: missing, or no longer hashing to their names, and fetched again.
    unheld: BTreeSet<TreeHash>,
    /// The modules to fetch, which is the `url` rows alone.
    fetches: BTreeSet<ModuleAcquisition>,
    /// Every foreign provider, however delivered, with the package and directory it belongs to — what a link needs, where the two above are what a fetch needs.
    providers: Vec<Provider>,
}

/// One foreign provider a package of a graph declares: the package, the directory its manifest sits in and a carried module's path is read from, the provider's handle, and what it states.
#[derive(Debug, Clone)]
pub struct Provider {
    pub package: String,
    pub directory: PathBuf,
    pub name: String,
    pub foreign: Foreign,
}

/// Every foreign provider the governing package's graph declares.
///
/// One walk with the fetch's, for the reason `acquisitions` gives: resolution is where a directory comes from, and a second traversal could resolve a row differently.
pub fn declared_modules(governing: &Governing) -> Result<Vec<Provider>, Box<Report>> {
    Ok(acquisitions(governing)?.providers)
}

/// What a graph's manifests pin, by the hash each is accepted against: what its project's own cabinet keeps of its sources and its foreign modules ([`Reach`](crate::Reach)).
#[derive(Default)]
pub struct Pins {
    /// Every tree a dependency row pins.
    pub trees: BTreeSet<TreeHash>,
    /// Every foreign module a `url` row fetches.
    pub modules: BTreeSet<FileHash>,
}

/// What the governing package's graph pins, read in the walk its fetch reads it in, for the reason `acquisitions` gives.
pub fn pins(governing: &Governing) -> Result<Pins, Box<Report>> {
    let reachable = acquisitions(governing)?;

    Ok(Pins {
        trees: reachable
            .packages
            .into_iter()
            .map(|acquisition| acquisition.hash().clone())
            .collect(),
        modules: reachable
            .fetches
            .into_iter()
            .map(|acquisition| acquisition.hash)
            .collect(),
    })
}

/// Every acquisition reachable through manifests that are readable *now*, a delivered tree's only where the cabinet holds it, and every foreign module those manifests name.
///
/// A manifest that does not read is passed over, this walk needing only somewhere further to look: refusing it is `order`'s, which [`curate`] asks once nothing is left to fetch and every other reader of this walk stands behind.
///
/// Both are collected in the one walk because both are read off the same manifests. A second traversal would have to resolve each dependency row a second time to find them, and resolution is where a cabinet path comes from — so the two walks could disagree about which tree a row meant.
fn acquisitions(governing: &Governing) -> Result<Reachable, Box<Report>> {
    let mut reachable = Reachable::default();
    let mut seen = BTreeSet::new();
    let mut frontier = vec![(
        governing.package.clone(),
        governing.directory.clone(),
        None::<Delivered>,
    )];

    while let Some((package, directory, delivered)) = frontier.pop() {
        if !seen.insert(package.name.clone()) {
            continue;
        }
        // A delivered package's rows are its publisher's to write, wherever they lead.
        let keeper = |catalogued| match (&delivered, catalogued) {
            (Some(_), _) => Keeper::Publisher(package.name.clone()),
            (None, true) => Keeper::Catalog,
            (None, false) => Keeper::Pin,
        };

        for (name, foreign) in &package.foreign {
            // A carried file needs no fetch: it is in the tree already, and what it must be is checked where it is read rather than here. Every target's is fetched, since nothing here knows which target a build will ask for.
            for (target, delivery) in Target::ALL
                .into_iter()
                .filter_map(|target| Some((target, foreign.delivery(target)?)))
            {
                if let Module::Fetched(url) = &delivery.module {
                    reachable.fetches.insert(ModuleAcquisition {
                        package: package.name.clone(),
                        name: name.clone(),
                        target,
                        url: url.clone(),
                        hash: delivery.hash.clone(),
                        written: Row::of(
                            governing.manifest_of(&directory),
                            ["foreign", name.as_str(), target.spelled()],
                        ),
                        keeper: keeper(false),
                    });
                }
            }

            reachable.providers.push(Provider {
                package: package.name.clone(),
                directory: directory.clone(),
                name: name.clone(),
                foreign: foreign.clone(),
            });
        }

        for (name, row) in &package.dependencies {
            // Held to what the delivery's hash covers before anything is resolved, as the order walk holds it: a row of a delivered package that leaves its tree is refused, never fetched for nor followed.
            let within = match &delivered {
                Some(delivered) => delivered.follow(&package.name, name, row)?,
                None => None,
            };

            // A `catalog` marker names a row the umbrella holds, and *that* row is what this walk must realize — so it is resolved before the dispatch below, leaving the fetchable arm the only place a fetch is decided. Resolved after instead, a fetchable catalog row would be acquired by nobody: the marker would land in the cabinet at a hash nothing had put there, and `order` would refuse it naming `curate`, which had just declined to fetch it. A member marker names a directory rather than a row, so only this one indirects.
            //
            // The base travels with the row because a relative `path` is relative to whoever wrote it: the umbrella's root for a catalog row, the depending package's own directory otherwise. `order` reads it the same way, at `Walk::point`'s catalog arm.
            let (row, base, written, keeper) = match row {
                Dependency::Catalog => match catalogued(governing, name) {
                    Some(row) => (
                        row,
                        governing.root.as_path(),
                        Row::of(governing.root.join(MANIFEST), ["catalog", name.as_str()]),
                        keeper(true),
                    ),
                    None => continue,
                },
                row => (
                    row,
                    directory.as_path(),
                    Row::of(
                        governing.manifest_of(&directory),
                        ["dependencies", name.as_str()],
                    ),
                    keeper(false),
                ),
            };

            let (resolved, delivery) = match row {
                // A pin of a name the umbrella enumerates is `order`'s to refuse, and it does, naming the member; what this walk declines is to fetch on its behalf first, since a fetch is a network action and a refused row earns none.
                Dependency::Git { .. } if governing.members.contains_key(name) => continue,
                Dependency::Git { url, rev, hash } => {
                    reachable.packages.insert(Acquisition {
                        name: name.clone(),
                        url: url.clone(),
                        snapshot: Snapshot {
                            rev: rev.clone(),
                            hash: hash.clone(),
                        },
                        written: written.clone(),
                        keeper,
                    });

                    // Walked only where the cabinet holds it, so no manifest edited in the cabinet names what is fetched; one not held is fetched by the round this walk begins, and walked in the next.
                    match governing.cabinet.tree(hash.tree()) {
                        Ok(tree) => (tree, Some(Delivered::of(name, written))),
                        Err(_) => {
                            reachable.unheld.insert(hash.tree().clone());
                            continue;
                        }
                    }
                }
                Dependency::Path { path } => (base.join(path), within),
                // A member is on disk already, and governance refused every entry no manifest answers before this walk began; a name the roster lacks is `order`'s to refuse, and this walk only needs somewhere further to look.
                Dependency::Member => match governing.members.get(name) {
                    Some(directory) => (directory.clone(), None),
                    None => continue,
                },
                // Unreachable: a catalog row may name no marker (`Document::umbrella` refuses one), so the resolution above lands on a fetchable or `path` row or on nothing.
                Dependency::Catalog => continue,
            };

            // One that is no package's, or does not read, is `order`'s to refuse.
            if let Ok(Manifest::Package(package)) = Manifest::from_path(&resolved.join(MANIFEST)) {
                frontier.push((package, resolved, delivery));
            }
        }
    }

    Ok(reachable)
}

/// Deliver one foreign module, held to its pin before it is filed, `arrived` told once its transport has delivered.
///
/// **Shelled out, as `git` is, and for the reason [`deliver_module`] gives.** Acceptance is by hash, so any transport may deliver the bytes — which makes the one already installed the right one to use rather than an HTTP client vendored into this crate. What `curate` owns is the criterion, not the download.
fn fetch_module(
    cabinet: &Cabinet,
    acquisition: &ModuleAcquisition,
    mut arrived: impl FnMut(),
) -> Result<(), Box<Report>> {
    deliver_module(
        cabinet,
        &acquisition.url,
        acquisition.target,
        &format!(
            "the foreign module `{}` of `{}`",
            acquisition.name, acquisition.package
        ),
        &acquisition.written,
        |delivered| accept_module(delivered, acquisition),
        |delivering| {
            if matches!(delivering, Delivering::Arrived) {
                arrived();
            }
        },
    )?;

    Ok(())
}

/// Hold the delivered module's digest to its pin, or refuse stating both digests.
fn accept_module(delivered: &FileHash, acquisition: &ModuleAcquisition) -> Result<(), Box<Report>> {
    if delivered != &acquisition.hash {
        // The same two conditions `Delivery::bytes` states, with the likely one inverted: bytes that arrived from elsewhere changed without you, where bytes you build change because you built them.
        let refused = Refused::of("hash mismatch")
            .stating(format_args!(
                "the foreign module `{}` of `{}` was fetched from `{}`",
                acquisition.name, acquisition.package, acquisition.url
            ))
            .stating(format_args!("obtained: {}", Code(delivered)))
            .stating(format_args!("expected: {}", Code(&acquisition.hash)))
            .stating("intended if the publisher re-cut this version and said so, or you repointed this row yourself")
            .stating("pay close attention if nothing announced a change")
            .stating("an artifact replaced in place, under a version already published, is what a compromised release looks like")
            .stating("this hash is the only thing that noticed");

        return Err(acquisition.written.refuse_at(
            "hash",
            acquisition.keeper.mend(refused, || {
                format!(
                    "{} --refresh",
                    Subject::Foreign(acquisition.target).invocation(&acquisition.name)
                )
            }),
        ));
    }

    Ok(())
}

/// The row the governing umbrella's `[catalog]` files under `name`, when one governs and it holds that name.
///
/// A row rather than a directory, because where it points is the caller's question and *what it is* decides how: a fetchable one has to be acquired before it points anywhere at all.
fn catalogued<'a>(governing: &'a Governing, name: &str) -> Option<&'a Dependency> {
    governing.umbrella.as_ref()?.catalog.get(name)
}

/// Deliver `acquisition`, held to its pin before a file of it is written, `arrived` told once its transport has delivered.
fn fetch(
    cabinet: &Cabinet,
    acquisition: &Acquisition,
    mut arrived: impl FnMut(),
) -> Result<(), Box<Report>> {
    deliver_tree(
        cabinet,
        &acquisition.url,
        &acquisition.snapshot.rev,
        &acquisition.written,
        |delivered| accept(delivered, acquisition),
        |_| {},
        |delivering| {
            if matches!(delivering, Delivering::Arrived) {
                arrived();
            }
        },
    )?;

    Ok(())
}

/// Hold the delivered tree's digest to its pin, and the pin to the `rev` beside it, or refuse stating what the row states and what it would state of this delivery, saying how the row is mended where a command mends it.
fn accept(delivered: &TreeHash, acquisition: &Acquisition) -> Result<(), Box<Report>> {
    let Snapshot { rev, hash } = &acquisition.snapshot;
    let held = hash.held_to(rev);
    if held.is_ok() && delivered == hash.tree() {
        return Ok(());
    }

    let compared = |refused: Refused| {
        refused
            .stating(format_args!(
                "the dependency `{}` was fetched from `{}` at `{rev}`",
                acquisition.name, acquisition.url
            ))
            .stating(format_args!(
                "obtained: {}",
                Code(TreePin::of(delivered.clone(), rev))
            ))
            .stating(format_args!("expected: {}", Code(hash)))
    };
    let half_edited = held.is_err();
    let refused = match held {
        // The row says of itself that it was edited by half, so nothing is said of a history rewritten.
        Err(said) => compared(Refused::saying(said)),
        // The two conditions the module refusals state, with the discriminator a *tree* has and a file does not: what the row pins decides whether the delivery could have moved at all.
        Ok(()) => compared(Refused::of("hash mismatch"))
            .stating("intended if this row pins a branch or a tag, and it has moved")
            .stating("pay close attention if this row pins a commit, which should not move")
            .stating("a tree that changed under one means its history was rewritten")
            .stating("intended too if the pin was derived from a checkout that converted the tree's files, by their line endings or a filter, since a delivery reads them as committed"),
    };

    let mended = acquisition.keeper.mend(refused, || {
        format!("curios pin dependency {} --refresh", acquisition.name)
    });

    Err(acquisition.written.refuse(match half_edited {
        true => acquisition.keeper.half_edited(mended),
        false => mended,
    }))
}
