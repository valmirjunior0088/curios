//! What the stored images hold of themselves: each archive validating, a truncated one refused, each image's record of what it read and what precedes it, the digests a record sits ahead of, the record a root's establishing walk filed, what the stored image costs, and what `/std`'s documentation record says of its names: a conversion answering what its name says, each declaration standing at one path, and every public name documented.

use {
    super::*,
    curios_common::{Authored, Qualifier, SourceName, Style, digest},
    curios_core::{Global, Item, ItemRun, Size},
    curios_document::{Declaration, Kind, Marked},
    curios_prelude_build::std_directory,
    curios_surface::Anchors,
    curios_unit::{Record, segments},
    std::collections::{BTreeMap, BTreeSet},
};

/// The record ahead of the image `bytes` of `root`, and the index behind it.
fn recorded(root: &str, bytes: &'static [u8]) -> (Record, &'static [u8]) {
    let (record, unit) = segments(bytes).unwrap_or_else(|| panic!("/{root} is a stored unit"));
    let record = curios_archive::from_bytes::<Record>(record)
        .unwrap_or_else(|error| panic!("/{root} record restores: {error}"));

    (record, unit)
}

/// The record of each root's image, in the fold's order.
fn records() -> [Record; 2] {
    ROOTS.map(|(root, bytes, _)| recorded(root, bytes).0)
}

/// Each lowered item a restored unit of the prelude keeps as it was stored archives again to the bytes it was stored as, which a filing hands on as they are ([`curios_lower::PreparedText::items_blobs`]).
#[test]
fn an_item_kept_as_it_was_stored_archives_again_to_its_stored_bytes() {
    with_prelude(|units| {
        let mut kept = 0;
        for text in units.iter().filter_map(|unit| unit.text()) {
            let items = &text.core().items;
            for place in items.places() {
                let Some(stored) = items.part(place) else {
                    continue;
                };
                assert!(
                    curios_archive::to_bytes(&items[place])
                        .is_ok_and(|made| *made == *stored.bytes.as_slice()),
                    "item {place} archives again to the bytes it was stored as"
                );
                kept += 1;
            }
        }
        assert!(kept > 0, "the prelude keeps items as they were stored");
    });
}

/// Each declaration a restored unit of the prelude holds is the one it is named by: digested again, it has the digest it was stored under, which the certifier's walk takes into the key it finds a verdict by and does not compute again.
#[test]
fn a_declaration_restored_has_the_digest_it_was_stored_under() {
    with_prelude(|units| {
        let mut held = 0;
        for unit in units {
            let items = &unit.core().items;
            for place in items.places() {
                let stored = items.part(place).expect("an image stores each declaration");
                assert_eq!(
                    ItemRun::identity(&items[place]),
                    Ok(stored.digest),
                    "{:?} is the declaration it was stored as",
                    items.names(place).first()
                );
                held += 1;
            }
        }
        assert!(held > 0, "the prelude declares something");
    });
}

/// Each root's documentation record archives again to the bytes its image holds, so nothing in one is written in an order, or by an address, of the run that wrote it. No unit holds a record, so what the pipeline's suite holds of two units compiled apart (`assert_stored_alike`) never sees one; and these are the library's own, every kind of declaration a page shows among them, where that suite's units are small.
#[test]
fn a_documentation_record_archives_again_to_its_stored_bytes() {
    let stored = ROOTS.into_iter().zip(DOCUMENTATION);
    for (record, ((root, ..), stored)) in documentation().iter().zip(stored) {
        assert!(
            curios_archive::to_bytes(record).is_ok_and(|made| *made == *stored),
            "/{root}'s record archives again to the bytes it was stored as"
        );
    }
}

#[test]
fn embedded_archives_validate() {
    for archived in validate_archives() {
        archived.unwrap();
    }
}

#[test]
fn a_truncated_archive_is_rejected() {
    for (root, bytes, pack) in ROOTS {
        assert!(validate_bytes(root, &bytes[..bytes.len() / 2], pack).is_err());
        assert!(validate_bytes(root, bytes, &pack[..pack.len() / 2]).is_err());
    }
}

/// A place in the image is spelled by its source's name: the image was read in a checkout no compiler carrying it names, so its sources hold their names and no file, and a report placed in the library reads `/std/…` wherever its reader stands.
#[test]
fn a_place_in_the_image_is_spelled_by_its_sources_name() {
    with_prelude(|prelude| {
        let std = prelude.last().expect("the prelude ends in /std");
        let anchors = std.text().expect("/std is written as a program").anchors();
        let reverse = Global::Authored(Authored::from(["std", "List", "reverse"]));
        let label = Anchors::label(&[anchors], &reverse).expect("`reverse` is written");

        assert_eq!(label.source.file(), None);
        // The line is the library's to move: the place is held to its source's name and to the column a `pub def` writes its name at.
        let place = label.place(&Style::plain());
        assert!(
            place.starts_with("/std/List.crs:") && place.ends_with(":9"),
            "{place}"
        );
    });
}

/// `/sys` is supplied whole by the maker — no file is read and nothing precedes it — so its record says so, which is what keeps a source tree from ever claiming to be the one it came from.
#[test]
fn the_sys_image_records_no_reads_and_no_predecessor() {
    let [sys, _] = records();

    assert!(sys.reads.is_empty());
    assert!(sys.after.is_empty());
}

/// The digest a record names its predecessor by is the one that predecessor's own record names itself by: the chain is checkable from the records alone.
#[test]
fn the_std_image_records_the_sys_image_as_its_predecessor() {
    let [sys, std] = records();

    assert_eq!(std.after, [(Qualifier::from(["sys"]).join(), sys.unit)]);
}

/// The read set is closed and every authored module is registered, so the record and the tree agree exactly: the record is the compiler's own account of which sources the image came from.
#[test]
fn the_std_record_names_every_authored_source_and_no_other() {
    let directory = std_directory();
    let authored = crate::tests::authored()
        .into_iter()
        .map(|path| {
            let below = path
                .strip_prefix(&directory)
                .expect("an authored source of `/std`");
            SourceName::of("std", below).expect("a plain path")
        })
        .collect::<BTreeSet<_>>();

    let [_, std] = records();
    let recorded = std
        .reads
        .iter()
        .map(|(name, _)| name.clone())
        .collect::<BTreeSet<_>>();

    assert_eq!(recorded, authored);
}

/// The type former a definition answers, as its head writes it: the declaration the first name after the head's last `->` outside brackets names. `None` where that is a word of the language, a sort.
fn answered(declaration: &Declaration) -> Option<&Authored> {
    let text = &declaration.signature.text;
    let mut depth = 0_usize;
    let mut arrow = None;
    for (at, character) in text.char_indices() {
        match character {
            '(' | '{' | '[' => depth += 1,
            ')' | '}' | ']' => depth = depth.saturating_sub(1),
            '-' if depth == 0 && text[at..].starts_with("->") => arrow = Some(at),
            _ => {}
        }
    }
    let arrow = arrow?;
    match &declaration
        .signature
        .marks
        .iter()
        .find(|mark| mark.start > arrow)?
        .marked
    {
        Marked::Name { referent, .. } => Some(referent),
        Marked::Word(_) => None,
    }
}

/// A conversion of `/std` can fail exactly where its name says `try_`: `of`, `of_T` and `to_T` are total or take the proof of their bound, and `try_of`, `try_of_T` and `try_to_T` decide it, answering an `Option`, or a `Result` where the refusal says more. A conversion to the very type it answers, `Result/to_option` or `Option/to_result`, answers it by its name.
#[test]
fn a_conversion_answers_an_option_or_a_result_exactly_where_its_name_says_try() {
    let records = documentation();
    let std = records.last().expect("the prelude ends in /std");
    let mut misnamed = BTreeSet::new();
    for module in &std.modules {
        for declaration in module
            .declarations()
            .filter(|declaration| declaration.kind == Kind::Definition)
        {
            let name = declaration.name.as_str();
            let (tried, plain) = name
                .strip_prefix("try_")
                .map_or((false, name), |plain| (true, plain));
            // `of` alone names no type, so what it answers is held to its name as it stands.
            let Some(target) = plain
                .strip_prefix("of_")
                .or_else(|| plain.strip_prefix("to_"))
                .or_else(|| (plain == "of").then_some(""))
            else {
                continue;
            };
            let decides = answered(declaration).is_some_and(|former| {
                ["Option", "Result"].contains(&former.label())
                    && !former.label().eq_ignore_ascii_case(target)
            });
            if decides != tried {
                misnamed.insert(format!("{}/{name}", module.path.join()));
            }
        }
    }

    assert!(
        misnamed.is_empty(),
        "named against what they answer: {misnamed:?}"
    );
}

/// A declaration of `/std` is listed on one page of its record: a module that re-exports another's declaration lists it beside its own, so a declaration on two pages is read at two paths. The one exception is a namesake, the declaration a module of its name opens on: `pub use X/{def X}` makes it and its module one place, which its module's page and its parent's both list. A witness has no name, and no path to read it at.
#[test]
fn a_declaration_of_std_is_listed_on_one_page() {
    let records = documentation();
    let std = records.last().expect("the prelude ends in /std");
    let mut pages = BTreeMap::<String, (String, BTreeSet<Qualifier>)>::new();
    for module in &std.modules {
        for (declaration, named) in module
            .declarations()
            .filter_map(|declaration| Some((declaration, declaration.named?)))
        {
            pages
                .entry(named.join())
                .or_insert_with(|| (declaration.name.clone(), BTreeSet::new()))
                .1
                .insert(module.path);
        }
    }
    let twice: Vec<_> = pages
        .into_iter()
        .filter(|(_, (name, listed))| {
            let namesake = listed.len() == 2
                && listed
                    .iter()
                    .any(|page| page.last() == name && listed.contains(&page.without_last()));
            listed.len() > 1 && !namesake
        })
        .collect();

    assert!(twice.is_empty(), "listed on two pages: {twice:?}");
}

/// Every public name of `/std` carries its documentation: each declaration its record lists, and each member with a name — a constructor, a field of an open structure, a member of a concept. A witness has no name, and a superclass edge no label, so neither has a place to say anything.
#[test]
fn every_public_name_of_std_carries_its_documentation() {
    let records = documentation();
    let std = records.last().expect("the prelude ends in /std");
    let said = |prose: &Option<Vec<String>>| prose.as_ref().is_some_and(|lines| !lines.is_empty());
    let mut silent = BTreeSet::new();
    for module in &std.modules {
        for (declaration, named) in module
            .declarations()
            .filter_map(|declaration| Some((declaration, declaration.named?)))
        {
            if !said(&declaration.prose) {
                silent.insert(named.join());
            }
            for member in declaration
                .members
                .iter()
                .filter(|member| !member.name.is_empty() && !said(&member.prose))
            {
                silent.insert(format!("{}/{}", named.join(), member.name));
            }
        }
    }

    assert!(
        silent.is_empty(),
        "{} public names say nothing: {silent:#?}",
        silent.len()
    );
}

/// No byte of the prelude's images holds the directory they were built in: what an image keeps of a source is its name, so one tree built in two directories is one image, and a compiler carries no directory of the machine that built it.
#[test]
fn no_image_holds_the_directory_it_was_built_in() {
    let built_in = std_directory();
    let built_in = built_in.to_string_lossy();
    let images =
        ROOTS
            .into_iter()
            .zip(DOCUMENTATION)
            .flat_map(|((root, bytes, pack), documentation)| {
                [(root, bytes), (root, pack), (root, documentation)]
            });

    for (image, bytes) in images {
        assert!(
            !bytes
                .windows(built_in.len())
                .any(|window| window == built_in.as_bytes()),
            "an image of /{image} holds {built_in}"
        );
    }
}

/// The record ahead of each image digests exactly the index behind it, as an object's record digests the index it was filed with.
#[test]
fn each_record_digests_the_index_it_sits_ahead_of() {
    for (root, bytes, _) in ROOTS {
        let (record, unit) = recorded(root, bytes);

        assert_eq!(record.unit, digest(unit));
    }
}

/// **What a compilation believes of the prelude is what the establishing walk concluded, asked of the restored bytes.** The build that makes the images walks each root with the certifier and panics on the first refusal, then images the unit beside the record that walk filed (`curios-prelude-build/src/compile.rs`); every compilation mounts those bytes and never walks them again ([the soundness board](../../../documentation/design/soundness/the-soundness-board.md)'s second boundary), so the three things a mount reads off the record are asked here and nowhere else.
///
/// The record must **answer for every name** its unit holds: a mounted record is read per name (`curios_unit::Filed`), so a root whose record named fewer definitions than the root holds would fail the first compilation that reads one it misses. It must file a **vector for every former**: positivity composes through the vector the certifier filed, read per name the same way. And the unit must carry no **positional identity**, in a term (`unfinished_of`) or a witness's name (`validate_stored_identities`), asked over what was restored, since an index two compilations can both hand out aliases silently rather than failing: the certifier asks it of a module as it arrives, and what a unit stores is that module as the walk stated it.
#[test]
fn every_root_restores_the_record_its_establishing_walk_filed() {
    with_prelude(|prelude| {
        for root in prelude {
            let (core, certification) = (root.core(), root.certification());
            curios_core::validate_stored_identities(core, root.mounts())
                .unwrap_or_else(|found| panic!("a restored root: {found}"));
            assert_eq!(
                curios_core::unfinished_of(core.items.iter()),
                BTreeSet::new()
            );
            for place in core.items.places() {
                for name in core.items.names(place) {
                    assert!(
                        certification.totality(&name).is_some(),
                        "a restored root's record classifies no {}",
                        name.faithful()
                    );
                }
            }
            for (name, _) in core.nominals() {
                assert!(
                    certification.polarities(name).is_some()
                        && certification.variances(name).is_some(),
                    "a restored root's record files no vector for {}",
                    name.faithful()
                );
            }
        }
    });
}

/// **The record files how a list function applies its callback.** `/std/List/any` hands `pred` an element of `l`, and a recursion through a callback handed to it is graded by that: every application of `pred` its record files, its own and the one reached through its recursion, grades the element below `l`. Asked of the restored bytes, which every compilation reads it from.
#[test]
fn the_std_record_files_that_any_applies_its_predicate_below_its_list() {
    with_prelude(|prelude| {
        let (root, any) = prelude
            .iter()
            .find_map(|root| {
                let name = root
                    .core()
                    .items
                    .iter()
                    .flat_map(Item::declared_names)
                    .find(|name| name.faithful().to_string() == "/std/List/any")?;
                Some((root, name))
            })
            .expect("the prelude declares /std/List/any");
        let applied = root
            .certification()
            .applications(&any)
            .and_then(|applications| applications.part(&[])?.of(2))
            .expect("/std/List/any's record files how it applies `pred`");

        assert!(
            !applied.is_empty()
                && applied
                    .iter()
                    .all(|application| application.entry(1, 0) == Size::Less),
            "{applied:?}"
        );
    });
}
