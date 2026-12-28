//! A project's own cabinet, collected to what the project reaches ([`Reach`]): an object for every unit its packages' graphs fold and for every executable's own declarations, built and tested; a payload for every executable and every test subject, on every target; every tree and foreign module its manifests pin; and nothing else, of the cabinet or of `.curios/`. A filing command collects it as it ends, and the `wonder` server after a check that filed.
//!
//! **A project's own alone.** A cabinet named for every project a run sees (`CURIOS_CABINET`) is filed into by projects no run knows of, so it is collected within each address alone (`Packs::collect`), and no caller hands one here.
//!
//! **Nothing where the reach is not whole.** A manifest refused, a member missing or a tree not yet curated leaves the cabinet as it stands, since a reach read in part would take away what the part not read reaches.
//!
//! **Set aside, read again, and only then taken away.** Another command may be writing a row for what this one takes: `curios pin` files what it fetched before it writes its row, and a tree no row names may stand from before. So what the project was not seen to reach is moved out of its place first, into a staging of the cabinet, and the manifests are read once more ([`settle`]). A row written before that second reading is read by it, and what it names put back; one written after it was written with the place empty already, which `pin` looks for once its row is there.
//!
//! **What no family holds goes too.** An entry of `.curios/` or of the cabinet that is none of the running compiler's families — what a layout moved away from left behind, a family an older compiler kept — is taken away with the rest, so a move of the layout needs no migration. A name holding a dot is a staging, the extension or the prefix of what a filer, a fetch or a pin has yet to rename into place or a collection to take away, and stays until it is [`STALE`](crate::STALE): every key a family files under is a digest, an address, a scheme's or a target's name or a family's own, none of which holds a dot.

#[cfg(test)]
mod tests;

use {
    crate::{entry_address, mounted_address, payload_address, unkept},
    curios_module::UnitSource,
    curios_package::{Cabinet, Families, Products, Reach, Reached, Target, compiler, staged},
    curios_pipeline::fold_sources,
    curios_surface::Compiled,
    std::{
        collections::{BTreeMap, BTreeSet},
        fs, io, iter,
        path::{Path, PathBuf},
        time::SystemTime,
    },
};

/// What stays of a project's own cabinet and of its `.curios/`: each directory something may be taken from, with the entries of it that are not.
type Kept = Vec<(PathBuf, BTreeSet<PathBuf>)>;

/// Take away from the own cabinet of the project at `root`, and from its `.curios/`, everything the project does not reach, a staging only once it is a day old at `now` (`STALE`): set aside first, and put back where a second reading of the manifests says anything but what the first did. A cabinet no staging can be made in is left as it stands.
pub fn collect_project(root: &Path, now: SystemTime) {
    let Some(kept) = reached(root) else {
        return;
    };
    let strays = strays(&kept, now);
    if strays.is_empty() {
        return;
    }

    let _ = staged(&Cabinet::of(root, None), |staging| {
        settle(root, &kept, set_aside(strays, staging));

        Ok(())
    });
}

/// What the project at `root` reaches, as what stays of its own cabinet and of its `.curios/`: `None` where that cannot be read whole ([`Reach::of`]), where a link stands in the cabinet's way ([`Cabinet::opened`]), and for a delivered tree ([`Cabinet::holding`]).
fn reached(root: &Path) -> Option<Kept> {
    // A delivered tree files into the cabinet that delivered it, which is another project's to collect: by this one's reach, that project's own would go.
    if Cabinet::holding(root).is_some() {
        return None;
    }

    let reach = Reach::of(root).ok()?;
    // Asked once the reach is read, so last before anything is taken away.
    let cabinet = Cabinet::opened(root, None).ok()?;
    let products = Products::at(root.to_path_buf());
    let families = cabinet.families();

    let mut kept: Kept = vec![
        (
            products.directory(),
            products
                .families()
                .into_iter()
                .chain([cabinet.directory().to_path_buf()])
                .collect(),
        ),
        (
            cabinet.directory().to_path_buf(),
            cabinet.families().all().into(),
        ),
    ];
    // A compiler that cannot name itself filed no object, and has none of its own to tell from the rest.
    if let Ok(compiler) = compiler(&cabinet) {
        let payloads = reach.packages.iter().flat_map(payloads).collect::<Vec<_>>();
        kept.extend(nested(
            &families.objects,
            reach
                .packages
                .iter()
                .flat_map(addresses)
                .chain(payloads.iter().cloned())
                .map(|address| cabinet.object(&compiler, &address)),
            cabinet.objects_beside(&compiler),
        ));
        // An executable's object holds a payload for each target, and nothing a target does not name.
        kept.extend(payloads.iter().map(|address| {
            (
                cabinet.object(&compiler, address),
                Target::ALL
                    .map(|target| cabinet.payload_for(&compiler, target, address))
                    .into(),
            )
        }));
    }
    kept.extend(nested(
        &families.sources,
        reach.trees.iter().map(|tree| cabinet.source(tree)),
        [],
    ));
    kept.extend(nested(
        &families.foreign,
        reach.modules.iter().map(|module| cabinet.foreign(module)),
        [],
    ));

    Some(kept)
}

/// Every entry of the directories `kept` lists that it does not keep, a staging only once it is [`STALE`](crate::STALE) at `now`.
fn strays(kept: &Kept, now: SystemTime) -> Vec<PathBuf> {
    kept.iter()
        .flat_map(|(directory, kept)| unkept(directory, kept, now))
        .collect()
}

/// An entry out of its place: the place, and where it is held until the project is read again.
struct Aside {
    place: PathBuf,
    held: PathBuf,
}

/// Move each of `strays` out of its place and into `staging`, each by one rename, so no reader meets a part of it. One that cannot be moved stays where it is.
fn set_aside(strays: Vec<PathBuf>, staging: &Path) -> Vec<Aside> {
    strays
        .into_iter()
        .enumerate()
        .filter_map(|(count, place)| {
            let held = staging.join(count.to_string());

            fs::rename(&place, &held)
                .is_ok()
                .then_some(Aside { place, held })
        })
        .collect()
}

/// Read what the project at `root` reaches once more, now that all of `aside` is out of its place, and put it back unless that is still what `kept` says: a row written since the first reading may name any of it, and the next collection tells which. What is not put back goes with the staging it is in. Nothing is read where nothing could be moved.
fn settle(root: &Path, kept: &Kept, aside: Vec<Aside>) {
    if aside.is_empty() || reached(root).as_ref() == Some(kept) {
        return;
    }

    let families = Cabinet::of(root, None).families();
    for entry in aside {
        put_back(entry, &families);
    }
}

/// Put `entry` back in its place, again where another collection takes the directory over it as it is.
///
/// **What stands in its place was filed since, and stays**: a tree or a module filed under its digest hashes to it, where what is held may have been altered, and an object is the later filing. A scheme's or a compiler's directory in one of `families` is no entry itself, so where one was made anew each entry it held goes back on its own.
fn put_back(entry: Aside, families: &Families) {
    let families = [
        families.sources.as_path(),
        families.foreign.as_path(),
        families.objects.as_path(),
    ];

    let mut work = vec![entry];
    while let Some(Aside { place, held }) = work.pop() {
        let Some(over) = place.parent() else {
            continue;
        };
        let Ok(standing) = fs::symlink_metadata(&held) else {
            continue;
        };
        if fs::create_dir_all(over).is_err() {
            continue;
        }
        // A rename puts a directory over none that holds anything, and a file over any file.
        if !standing.is_dir() && fs::symlink_metadata(&place).is_ok() {
            continue;
        }
        match fs::rename(&held, &place) {
            Err(error) if error.kind() == io::ErrorKind::NotFound => {
                work.push(Aside { place, held });
            }
            Err(_) if families.contains(&over) => work.extend(
                fs::read_dir(&held)
                    .into_iter()
                    .flatten()
                    .flatten()
                    .map(|entry| Aside {
                        place: place.join(entry.file_name()),
                        held: entry.path(),
                    }),
            ),
            _ => {}
        }
    }
}

/// Every address a compilation of `package` files a unit at: each unit of its graph, and each of its executables' own declarations, built and tested, as its fold addresses them.
fn addresses(package: &Reached) -> Vec<String> {
    let sources = fold_sources(&package.units);
    let stand_in = sources.first().and_then(UnitSource::stand_in);
    let units = sources
        .iter()
        .flat_map(|source| [mounted_address(source), mounted_address(&source.other())]);
    let entries = package.executables.iter().flat_map(|executable| {
        [Compiled::Built, Compiled::Tested].map(|compiled| {
            entry_address(
                &package.name,
                executable,
                Some(package.declares.as_slice()),
                compiled,
                stand_in,
            )
        })
    });

    units.chain(entries).collect()
}

/// The address each payload of `package` is filed at, whatever its target.
fn payloads(package: &Reached) -> Vec<String> {
    package
        .payloads()
        .iter()
        .map(|name| payload_address(&package.name, name))
        .collect()
}

/// What stays of the family at `family`, whose entries stand two levels down, under a hash scheme's directory or a compiler's: every such directory holding one of `entries`, those of them it holds, and every one of `whole`, which are left as they stand.
fn nested(
    family: &Path,
    entries: impl IntoIterator<Item = PathBuf>,
    whole: impl IntoIterator<Item = PathBuf>,
) -> Kept {
    let mut holding = BTreeMap::<PathBuf, BTreeSet<PathBuf>>::new();
    for entry in entries {
        if let Some(directory) = entry.parent().map(Path::to_path_buf) {
            holding.entry(directory).or_default().insert(entry);
        }
    }
    let directories = holding.keys().cloned().chain(whole).collect();

    iter::once((family.to_path_buf(), directories))
        .chain(holding)
        .collect()
}
