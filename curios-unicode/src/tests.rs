use crate::{
    property::{combining_class, held},
    test_support::*,
    *,
};

/// The scalars of a conformance case as the text they spell.
fn spelled(scalars: &[u32]) -> String {
    scalars
        .iter()
        .map(|&scalar| char::from_u32(scalar).expect("a conformance case holds scalars"))
        .collect()
}

/// The columns of a case are its source and its NFC, NFD, NFKC and NFKD forms: the third is the canonical decomposition of each of the first three, and the last of the last two.
#[test]
fn every_conformance_case_decomposes_into_the_form_it_states() {
    let cases = normalization_cases();
    assert!(!cases.is_empty());
    for case in &cases {
        let columns = case.each_ref().map(|scalars| spelled(scalars));
        for (place, form) in [(0, 2), (1, 2), (2, 2), (3, 4), (4, 4)] {
            assert_eq!(
                canonical_decomposition(&columns[place]),
                columns[form],
                "column {place} of {columns:?}"
            );
        }
    }
}

#[test]
fn every_conformance_case_segments_into_the_clusters_it_states() {
    let cases = grapheme_break_cases();
    let mut failed = Vec::new();

    for case in &cases {
        let text = spelled(&case.concat());
        let found: Vec<String> = graphemes(&text).map(str::to_string).collect();
        let stated: Vec<String> = case.iter().map(|cluster| spelled(cluster)).collect();
        if found != stated {
            failed.push(format!("{text:?}: found {found:?}, stated {stated:?}"));
        }
    }

    assert!(
        failed.is_empty(),
        "{} of {} cases segment otherwise:\n{}",
        failed.len(),
        cases.len(),
        failed.join("\n")
    );
}

/// Whether `runs` ascend and never meet, which is what a search by halves over them assumes.
fn ascend_apart(runs: impl Iterator<Item = (u32, u32)>) -> bool {
    let runs: Vec<(u32, u32)> = runs.collect();

    runs.iter().all(|(first, last)| first <= last)
        && runs.windows(2).all(|pair| pair[0].1 < pair[1].0)
}

#[test]
fn every_table_s_runs_ascend_apart() {
    assert!(ascend_apart(
        GRAPHEME_BREAK.iter().map(|&(first, last, _)| (first, last))
    ));
    assert!(ascend_apart(
        INDIC_CONJUNCT_BREAK
            .iter()
            .map(|&(first, last, _)| (first, last))
    ));
    assert!(ascend_apart(
        EAST_ASIAN_WIDTH
            .iter()
            .map(|&(first, last, _)| (first, last))
    ));
    assert!(ascend_apart(EXTENDED_PICTOGRAPHIC.iter().copied()));
    assert!(ascend_apart(EMOJI_PRESENTATION.iter().copied()));
    assert!(ascend_apart(DEFAULT_IGNORABLE.iter().copied()));
    assert!(ascend_apart(ALPHABETIC.iter().copied()));
    assert!(ascend_apart(NUMERIC.iter().copied()));
    assert!(ascend_apart(CONTROL.iter().copied()));
    assert!(ascend_apart(WHITE_SPACE.iter().copied()));
    assert!(ascend_apart(CASED.iter().copied()));
    assert!(ascend_apart(CASE_IGNORABLE.iter().copied()));
    assert!(ascend_apart(LOWERCASE.iter().copied()));
    assert!(ascend_apart(UPPERCASE.iter().copied()));
}

/// Every scalar folds to what the database's rows say, read through the records the build script gathers them into.
#[test]
fn every_scalar_folds_as_the_database_s_rows_say() {
    for scalar in '\0'..=char::MAX {
        let folded = case_folding(scalar).map(u32::from).collect::<Vec<_>>();

        assert_eq!(folded, casefold(u32::from(scalar)), "{scalar:?}");
    }
}

/// What the database says of a few scalars, one from each kind of answer.
#[test]
fn a_scalar_s_properties_are_the_database_s() {
    assert_eq!(grapheme_break('a'), GraphemeBreak::Other);
    assert_eq!(grapheme_break('\r'), GraphemeBreak::Cr);
    assert_eq!(grapheme_break('\u{301}'), GraphemeBreak::Extend);
    assert_eq!(grapheme_break('\u{200D}'), GraphemeBreak::Zwj);
    assert_eq!(
        grapheme_break('\u{1F1E6}'),
        GraphemeBreak::RegionalIndicator
    );
    assert_eq!(grapheme_break('\u{AC00}'), GraphemeBreak::Lv);
    assert_eq!(indic_conjunct_break('\u{94D}'), IndicConjunctBreak::Linker);
    assert_eq!(
        indic_conjunct_break('\u{915}'),
        IndicConjunctBreak::Consonant
    );
    assert_eq!(east_asian_width('a'), EastAsianWidth::Na);
    assert_eq!(east_asian_width('\u{65E5}'), EastAsianWidth::W);
    assert_eq!(east_asian_width('\u{1F680}'), EastAsianWidth::W);
    assert_eq!(east_asian_width('\u{231B}'), EastAsianWidth::W);
    assert_eq!(east_asian_width('\u{20AC}'), EastAsianWidth::A);
    assert!(is_emoji_presentation('\u{1F680}'));
    assert!(!is_emoji_presentation('\u{2600}'));
    assert!(is_extended_pictographic('\u{2600}'));
    assert!(is_default_ignorable('\u{200D}'));
    assert!(is_default_ignorable('\u{3164}'));
    assert!(is_default_ignorable('\u{E0041}'));
    assert!(!is_default_ignorable('a'));
    assert!(!is_extended_pictographic('a'));
    assert!(is_alphabetic('a'));
    assert!(is_alphabetic('\u{558}'));
    assert!(!is_alphabetic('1'));
    assert!(is_numeric('1'));
    assert!(is_numeric('\u{2163}'));
    assert!(is_numeric('\u{BD}'));
    assert!(!is_numeric('a'));
    assert!(is_control('\u{7F}'));
    assert!(!is_control(' '));
    assert!(is_white_space('\u{A0}'));
    assert!(!is_white_space('\u{200B}'));
}

/// Holds the packed table `/sys/unicode` names `name` to `code`, what its property gives each scalar, read as `/std` reads it: the byte of the page, and past the page the code of the run that holds the scalar, `missing` where none does. The runs ascend from where the page ends, and none could be one with the next.
fn check_property(name: &str, missing: u8, code: impl Fn(char) -> u8) {
    let table = packed_tables()
        .into_iter()
        .chain(packed_normalization())
        .find(|table| table.name == name)
        .expect("a packed table of the name");
    let (page, runs) = table.bytes.split_at(PACKED_PAGE as usize);
    assert_eq!(runs.len() % PACKED_RUN, 0, "{name}");
    let runs = runs
        .chunks(PACKED_RUN)
        .map(|run| {
            (
                u32::from_le_bytes([run[0], run[1], run[2], 0]),
                u32::from_le_bytes([run[3], run[4], run[5], 0]),
                run[6],
            )
        })
        .collect::<Vec<_>>();
    assert!(
        runs.iter().all(|&(first, ..)| PACKED_PAGE <= first)
            && ascend_apart(runs.iter().map(|&(first, last, _)| (first, last))),
        "{name}"
    );
    assert!(
        runs.windows(2)
            .all(|pair| pair[0].1 + 1 < pair[1].0 || pair[0].2 != pair[1].2),
        "{name}: two runs side by side share a code"
    );

    let packed = |scalar: char| {
        let scalar = u32::from(scalar);
        let after = runs.partition_point(|&(first, ..)| first <= scalar);
        page.get(scalar as usize).copied().unwrap_or_else(|| {
            runs[..after]
                .last()
                .filter(|&&(_, last, _)| scalar <= last)
                .map_or(missing, |&(.., code)| code)
        })
    };
    let wrong = ('\0'..=char::MAX)
        .filter(|&scalar| packed(scalar) != code(scalar))
        .map(|scalar| format!("U+{:04X}", u32::from(scalar)))
        .collect::<Vec<_>>();
    assert!(
        wrong.is_empty(),
        "{name}: the table says otherwise of {wrong:?}"
    );
}

/// Every property's packed table says of every scalar what the property's own runs do, on its page and past it, the table of a grapheme cluster what its three properties do.
#[test]
fn a_packed_table_says_of_every_scalar_what_its_property_does() {
    let binary: [(&str, &[(u32, u32)]); 9] = [
        ("emoji_presentation", EMOJI_PRESENTATION),
        ("cased", CASED),
        ("case_ignorable", CASE_IGNORABLE),
        ("lowercase", LOWERCASE),
        ("uppercase", UPPERCASE),
        ("alphabetic", ALPHABETIC),
        ("white_space", WHITE_SPACE),
        ("control", CONTROL),
        ("default_ignorable", DEFAULT_IGNORABLE),
    ];
    for (name, runs) in binary {
        check_property(name, 0, |scalar| u8::from(held(runs, scalar)));
    }
    check_property("combining_class", 0, combining_class);
    check_property(
        "east_asian_width",
        EAST_ASIAN_WIDTH_MISSING.code(),
        |scalar| east_asian_width(scalar).code(),
    );
    check_property("cluster_break", 0, |scalar| {
        grapheme_break(scalar).code()
            + PACKED_CONJUNCT * indic_conjunct_break(scalar).code()
            + PACKED_PICTOGRAPHIC * u8::from(is_extended_pictographic(scalar))
    });
}

/// What a mapping's records map `scalar` to, read as `/std` reads them: the record covering it, where `scalar` is one of the scalars it steps through, makes it the record's targets with the first moved as far as `scalar` is from the record's first; any other scalar stays itself.
fn by_records(records: &[(u32, u32, u8, &[u32])], scalar: u32) -> Vec<u32> {
    let covering = records
        .binary_search_by(
            |&(first, last, _, _)| match (scalar < first, last < scalar) {
                (true, _) => std::cmp::Ordering::Greater,
                (_, true) => std::cmp::Ordering::Less,
                _ => std::cmp::Ordering::Equal,
            },
        )
        .ok()
        .map(|record| records[record]);

    match covering {
        Some((first, _, step, targets)) if (scalar - first).is_multiple_of(u32::from(step)) => {
            let mut mapped = targets.to_vec();
            mapped[0] += scalar - first;
            mapped
        }
        _ => vec![scalar],
    }
}

/// What a mapping's rows map `scalar` to, as the database states it.
fn by_rows(rows: &[(u32, &[u32])], scalar: u32) -> Vec<u32> {
    rows.binary_search_by_key(&scalar, |&(from, _)| from)
        .map_or_else(|_| vec![scalar], |row| rows[row].1.to_vec())
}

/// A mapping's records ascend apart, step by one or two, become one to three scalars, and map every scalar as the database's rows do, which is what a reading of them in `/std` is held to.
#[test]
fn a_mapping_s_records_map_every_scalar_as_its_rows_do() {
    for (name, records, rows) in [
        ("upper", UPPER, UPPER_ROWS),
        ("lower", LOWER, LOWER_ROWS),
        ("fold", FOLD, FOLD_ROWS),
    ] {
        assert!(
            ascend_apart(records.iter().map(|&(first, last, _, _)| (first, last))),
            "{name}"
        );
        assert!(
            records.iter().all(|&(_, _, step, targets)| {
                (1..=2).contains(&step) && (1..=3).contains(&targets.len())
            }),
            "{name}"
        );

        let wrong: Vec<String> = (0..=0x10_FFFF)
            .filter(|&scalar| by_records(records, scalar) != by_rows(rows, scalar))
            .map(|scalar| format!("U+{scalar:04X}"))
            .collect();
        assert!(
            wrong.is_empty(),
            "{name}'s records map otherwise: {wrong:?}"
        );
    }
}

/// Every packed mapping maps every scalar as the database's rows do, read as `/std` reads it: a scalar the page holds becomes the one at its place there, and one past the page, or whose place holds U+0000, what the records make of it.
#[test]
fn a_packed_mapping_maps_every_scalar_as_its_rows_do() {
    let mappings = packed_mappings();
    let packed = |name: &str| -> &[u8] {
        let table = mappings.iter().find(|table| table.name == name);

        &table.expect("`/sys/unicode` names the table").bytes
    };
    let three = |bytes: &[u8]| u32::from_le_bytes([bytes[0], bytes[1], bytes[2], 0]);

    for (page, name, rows) in [
        ("upper_page", "upper", UPPER_ROWS),
        ("lower_page", "lower", LOWER_ROWS),
        ("fold_page", "fold", FOLD_ROWS),
    ] {
        let page: Vec<u32> = packed(page).chunks(3).map(three).collect();
        assert_eq!(page.len(), PACKED_PAGE as usize, "{name}");
        let unpacked: Vec<(u32, u32, u8, Vec<u32>)> = packed(name)
            .chunks(PACKED_RECORD)
            .map(|record| {
                let targets = record[8..].chunks(3).map(three);
                (
                    three(record),
                    three(&record[3..]),
                    record[6],
                    targets.take(usize::from(record[7])).collect(),
                )
            })
            .collect();
        let records: Vec<(u32, u32, u8, &[u32])> = unpacked
            .iter()
            .map(|(first, last, step, targets)| (*first, *last, *step, targets.as_slice()))
            .collect();

        let wrong: Vec<String> = (0..=0x10_FFFF)
            .filter(|&scalar| {
                let read = match page.get(scalar as usize) {
                    Some(&one) if one != 0 => vec![one],
                    _ => by_records(&records, scalar),
                };

                read != by_rows(rows, scalar)
            })
            .map(|scalar| format!("U+{scalar:04X}"))
            .collect();
        assert!(wrong.is_empty(), "{name} is packed otherwise: {wrong:?}");
    }
}

/// The decompositions are full and the composites primary: a scalar whose decomposition decomposes again is written as what it ends at, a compatibility decomposition other than the canonical one is written whole, however long, and a pair composes but where its composite is excluded — a singleton, a decomposition opening with a mark, or one the exclusions list.
#[test]
fn the_normalization_tables_hold_full_decompositions_and_primary_composites() {
    let decomposition = |table: &[(u32, &'static [u32])], scalar: u32| {
        table
            .binary_search_by_key(&scalar, |&(from, _)| from)
            .map(|found| table[found].1)
            .ok()
    };
    let composite = |first: u32, second: u32| {
        COMPOSITION
            .iter()
            .find(|&&(a, b, _)| (a, b) == (first, second))
            .map(|&(_, _, composite)| composite)
    };

    assert_eq!(
        decomposition(CANONICAL_DECOMPOSITION, 0x1E69),
        Some(&[0x73, 0x323, 0x307][..])
    );
    assert_eq!(decomposition(COMPATIBILITY_DECOMPOSITION, 0x1E69), None);
    assert_eq!(
        decomposition(COMPATIBILITY_DECOMPOSITION, 0xFB01),
        Some(&[0x66, 0x69][..])
    );
    assert_eq!(
        decomposition(COMPATIBILITY_DECOMPOSITION, 0xFDFA).map(<[u32]>::len),
        Some(18)
    );
    assert_eq!(decomposition(CANONICAL_DECOMPOSITION, 0xAC00), None);

    assert_eq!(composite(0x41, 0x30A), Some(0xC5));
    assert_eq!(composite(0x3A9, 0x301), Some(0x38F));
    assert!(
        COMPOSITION
            .iter()
            .all(|&(_, _, composite)| composite != 0x2126)
    );
    assert!(
        COMPOSITION
            .iter()
            .all(|&(_, _, composite)| composite != 0x344)
    );
    assert!(
        COMPOSITION
            .iter()
            .all(|&(_, _, composite)| composite != 0x958)
    );
    assert!(
        COMPOSITION
            .windows(2)
            .all(|pair| (pair[0].0, pair[0].1) < (pair[1].0, pair[1].1))
    );

    let class = |scalar: u32| {
        COMBINING_CLASS
            .iter()
            .find(|&&(first, last, _)| first <= scalar && scalar <= last)
            .map_or(0, |&(_, _, class)| class)
    };
    assert_eq!(class(0x301), 230);
    assert_eq!(class(0x323), 220);
    assert_eq!(class(0x41), 0);
}
