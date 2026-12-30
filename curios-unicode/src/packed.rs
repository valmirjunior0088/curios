//! The tables as `/sys` carries them: a property's a page of the codes of its first scalars and then a run of seven bytes a range, the three properties a grapheme cluster reads as one such table, a mapping's a page of what its first scalars become, three bytes each, beside records of seventeen, a decomposition's an entry of seven naming a run of a table of scalars, three bytes each, a composite nine, and each class set the codes its classes are read by.

use {
    crate::{
        ALPHABETIC, CANONICAL_DECOMPOSITION, CASE_IGNORABLE, CASED, COMBINING_CLASS,
        COMPATIBILITY_DECOMPOSITION, COMPOSITION, CONTROL, DEFAULT_IGNORABLE, EAST_ASIAN_WIDTH,
        EAST_ASIAN_WIDTH_MISSING, EMOJI_PRESENTATION, EXTENDED_PICTOGRAPHIC, EastAsianWidth, FOLD,
        GRAPHEME_BREAK, GRAPHEME_BREAK_MISSING, GraphemeBreak, INDIC_CONJUNCT_BREAK,
        INDIC_CONJUNCT_BREAK_MISSING, IndicConjunctBreak, LOWER, LOWERCASE, UPPER, UPPERCASE,
        WHITE_SPACE,
    },
    std::collections::BTreeMap,
};

/// How many bytes a run takes packed: its first scalar and its last, three bytes each, least significant first, then its class's code.
pub const PACKED_RUN: usize = 7;

/// How many scalars, from U+0000 on, a page holds: in a property's table the code of each, a byte each, and in a mapping's page what each becomes, three bytes each. The room of 37 runs, so that a run stands at [`PACKED_RUN`] times its place in the table, the page counted.
pub const PACKED_PAGE: u32 = 37 * PACKED_RUN as u32;

/// What a code of `Indic_Conjunct_Break` is counted in where one byte holds a scalar's three classes: past every code of `Grapheme_Cluster_Break`, which is counted in ones.
pub const PACKED_CONJUNCT: u8 = 16;

/// What `Extended_Pictographic` is counted in there: past every code of the two classes below it.
pub const PACKED_PICTOGRAPHIC: u8 = 64;

const _: () = assert!(
    GraphemeBreak::ALL.len() <= PACKED_CONJUNCT as usize
        && IndicConjunctBreak::ALL.len() * PACKED_CONJUNCT as usize <= PACKED_PICTOGRAPHIC as usize,
    "a byte holds a scalar's three classes apart"
);

/// How many bytes a mapping's record takes packed: its first scalar and its last, three bytes each, least significant first, the step between the scalars it covers, how many scalars each becomes, then three targets of three bytes each, a target the record does not have written as U+0000 so that every target is a scalar value.
pub const PACKED_RECORD: usize = 17;

/// How many bytes an entry of a decomposition takes packed: its scalar in three bytes, least significant first, the place the scalars it becomes start among the decomposition's scalars in three, then how many there are.
pub const PACKED_ENTRY: usize = 7;

/// How many bytes a composite takes packed: the first scalar of the pair it composes from in three bytes, least significant first, the second in three, then itself in three.
pub const PACKED_COMPOSITE: usize = 9;

/// One table packed for `/sys/unicode`.
pub struct PackedTable {
    /// The name `/sys/unicode` gives the table.
    pub name: &'static str,
    /// The table's bytes, its entries in the order of their scalars: a property's page of [`PACKED_PAGE`] codes, then the runs of the scalars past it as [`PACKED_RUN`] bytes each, with none for the class of the scalars no run names, and a binary property's each of code `1`; a mapping's page as what each of as many scalars becomes, three bytes each, and its records as [`PACKED_RECORD`] bytes, with none whose every scalar the page answers for; a decomposition's entries as [`PACKED_ENTRY`], with the scalars they name at three bytes each; and the composites as [`PACKED_COMPOSITE`].
    pub bytes: Vec<u8>,
}

/// One property's classes as `/sys` names their codes.
pub struct ClassCodes {
    /// The `/sys` module that names them, which is the property's name.
    pub property: &'static str,
    /// Each class's name and code, in the order of the codes.
    pub codes: Vec<(&'static str, u8)>,
    /// The code of the class of a scalar no run names.
    pub missing: u8,
}

/// A property's table: the code of every scalar the page holds, `missing` where no run names it, then the runs of the scalars past the page, one that goes past it written from where the page ends.
fn pack(missing: u8, runs: impl Iterator<Item = (u32, u32, u8)>) -> Vec<u8> {
    let runs = runs.collect::<Vec<_>>();
    let page = (0..PACKED_PAGE).map(|scalar| {
        runs.iter()
            .find(|&&(first, last, _)| first <= scalar && scalar <= last)
            .map_or(missing, |&(.., code)| code)
    });
    let past = runs
        .iter()
        .filter(|&&(_, last, _)| PACKED_PAGE <= last)
        .flat_map(|&(first, last, code)| {
            let [first_0, first_1, first_2] = three(first.max(PACKED_PAGE));
            let [last_0, last_1, last_2] = three(last);
            [first_0, first_1, first_2, last_0, last_1, last_2, code]
        });

    page.chain(past).collect()
}

fn classes<C: Copy>(table: &[(u32, u32, C)], missing: C, code: impl Fn(C) -> u8) -> Vec<u8> {
    pack(
        code(missing),
        table
            .iter()
            .map(|&(first, last, class)| (first, last, code(class))),
    )
}

/// The runs of the three properties UAX #29 reads of a scalar as the runs of one table, each run's code the three classes in one byte: `Grapheme_Cluster_Break`'s, `Indic_Conjunct_Break`'s counted in [`PACKED_CONJUNCT`], and [`PACKED_PICTOGRAPHIC`] where the scalar is `Extended_Pictographic`. Two scalars side by side share a run where they share all three.
///
/// A property's run adds its part of the code where it begins and takes it off past its last scalar, so one walk of those places in order reads every run.
fn clusters() -> Vec<(u32, u32, u8)> {
    assert_eq!(
        [
            GRAPHEME_BREAK_MISSING.code(),
            INDIC_CONJUNCT_BREAK_MISSING.code()
        ],
        [0, 0],
        "a scalar no run names adds nothing to a code"
    );
    let graphemes = GRAPHEME_BREAK
        .iter()
        .map(|&(first, last, class)| (first, last, class.code()));
    let conjuncts = INDIC_CONJUNCT_BREAK
        .iter()
        .map(|&(first, last, class)| (first, last, PACKED_CONJUNCT * class.code()));
    let pictographic = EXTENDED_PICTOGRAPHIC
        .iter()
        .map(|&(first, last)| (first, last, PACKED_PICTOGRAPHIC));

    let mut moves: BTreeMap<u32, i16> = BTreeMap::new();
    for (first, last, part) in graphemes.chain(conjuncts).chain(pictographic) {
        *moves.entry(first).or_default() += i16::from(part);
        *moves.entry(last + 1).or_default() -= i16::from(part);
    }

    let mut runs = Vec::new();
    let (mut since, mut code) = (0, 0i16);
    for (at, moved) in moves {
        if moved == 0 {
            continue;
        }
        if code != 0 {
            let code = u8::try_from(code).expect("a scalar's three classes fit a byte");
            runs.push((since, at - 1, code));
        }
        since = at;
        code += moved;
    }

    runs
}

fn binary(table: &[(u32, u32)]) -> Vec<u8> {
    pack(0, table.iter().map(|&(first, last)| (first, last, 1)))
}

/// A scalar, or a place among a table's scalars, in the three bytes a table spells it in, least significant first.
fn three(number: u32) -> [u8; 3] {
    let [low, middle, high, _] = number.to_le_bytes();
    [low, middle, high]
}

/// What each of a page's scalars becomes under a mapping, three bytes each: itself where no record steps through it, and U+0000 where it becomes several, which its record alone spells.
fn single(table: &[(u32, u32, u8, &[u32])]) -> Vec<u8> {
    (0..PACKED_PAGE)
        .flat_map(|scalar| {
            let record = table.iter().find(|&&(first, last, step, _)| {
                (first..=last).contains(&scalar) && (scalar - first).is_multiple_of(u32::from(step))
            });
            three(match record {
                None => scalar,
                Some(&(first, _, _, &[target])) => target + (scalar - first),
                Some(_) => 0,
            })
        })
        .collect()
}

/// A mapping's records, but those whose every scalar the page answers for.
fn records(table: &[(u32, u32, u8, &[u32])]) -> Vec<u8> {
    table
        .iter()
        .filter(|&&(_, last, _, targets)| PACKED_PAGE <= last || targets.len() != 1)
        .flat_map(|&(first, last, step, targets)| {
            let count = u8::try_from(targets.len()).expect("a scalar becomes at most three");
            let slots = (0..3).flat_map(|slot| three(targets.get(slot).copied().unwrap_or(0)));
            three(first)
                .into_iter()
                .chain(three(last))
                .chain([step, count])
                .chain(slots)
        })
        .collect()
}

/// Every property's table, packed for `/sys/unicode`, the three a grapheme cluster reads as one.
pub fn packed_tables() -> Vec<PackedTable> {
    vec![
        PackedTable {
            name: "cluster_break",
            bytes: pack(0, clusters().into_iter()),
        },
        PackedTable {
            name: "east_asian_width",
            bytes: classes(
                EAST_ASIAN_WIDTH,
                EAST_ASIAN_WIDTH_MISSING,
                EastAsianWidth::code,
            ),
        },
        PackedTable {
            name: "emoji_presentation",
            bytes: binary(EMOJI_PRESENTATION),
        },
        PackedTable {
            name: "cased",
            bytes: binary(CASED),
        },
        PackedTable {
            name: "case_ignorable",
            bytes: binary(CASE_IGNORABLE),
        },
        PackedTable {
            name: "lowercase",
            bytes: binary(LOWERCASE),
        },
        PackedTable {
            name: "uppercase",
            bytes: binary(UPPERCASE),
        },
        PackedTable {
            name: "alphabetic",
            bytes: binary(ALPHABETIC),
        },
        PackedTable {
            name: "white_space",
            bytes: binary(WHITE_SPACE),
        },
        PackedTable {
            name: "control",
            bytes: binary(CONTROL),
        },
        PackedTable {
            name: "default_ignorable",
            bytes: binary(DEFAULT_IGNORABLE),
        },
    ]
}

/// A decomposition as its two tables: its entries, in the order of their scalars, each naming the place its scalars start among the second table's and how many there are, and those scalars, three bytes each.
fn sequences(table: &[(u32, &[u32])]) -> (Vec<u8>, Vec<u8>) {
    let mut entries = Vec::new();
    let mut scalars = Vec::new();
    for &(scalar, targets) in table {
        let start =
            u32::try_from(scalars.len() / 3).expect("a decomposition's scalars fit three bytes");
        let count = u8::try_from(targets.len()).expect("a scalar decomposes to at most 255");
        entries.extend(three(scalar).into_iter().chain(three(start)).chain([count]));
        scalars.extend(targets.iter().flat_map(|&target| three(target)));
    }
    (entries, scalars)
}

/// Every table normalization reads, packed for `/sys/unicode`: the canonical combining classes as a property's table, each decomposition as its entries and the scalars they name, and the primary composites in the order of their pairs.
pub fn packed_normalization() -> Vec<PackedTable> {
    let (canonical, canonical_scalars) = sequences(CANONICAL_DECOMPOSITION);
    let (compatibility, compatibility_scalars) = sequences(COMPATIBILITY_DECOMPOSITION);
    vec![
        PackedTable {
            name: "combining_class",
            bytes: pack(0, COMBINING_CLASS.iter().copied()),
        },
        PackedTable {
            name: "canonical_decomposition",
            bytes: canonical,
        },
        PackedTable {
            name: "canonical_decomposition_scalars",
            bytes: canonical_scalars,
        },
        PackedTable {
            name: "compatibility_decomposition",
            bytes: compatibility,
        },
        PackedTable {
            name: "compatibility_decomposition_scalars",
            bytes: compatibility_scalars,
        },
        PackedTable {
            name: "composition",
            bytes: COMPOSITION
                .iter()
                .flat_map(|&(first, second, composite)| {
                    three(first)
                        .into_iter()
                        .chain(three(second))
                        .chain(three(composite))
                })
                .collect(),
        },
    ]
}

/// Every mapping, packed for `/sys/unicode`: its page, then its records.
pub fn packed_mappings() -> Vec<PackedTable> {
    [
        ("upper_page", "upper", UPPER),
        ("lower_page", "lower", LOWER),
        ("fold_page", "fold", FOLD),
    ]
    .into_iter()
    .flat_map(|(page, name, table)| {
        [
            PackedTable {
                name: page,
                bytes: single(table),
            },
            PackedTable {
                name,
                bytes: records(table),
            },
        ]
    })
    .collect()
}

fn codes<C: Copy>(
    all: &[C],
    sys_name: impl Fn(C) -> &'static str,
    code: impl Fn(C) -> u8,
) -> Vec<(&'static str, u8)> {
    all.iter()
        .map(|&class| (sys_name(class), code(class)))
        .collect()
}

/// Every class set, as `/sys` names its codes.
pub fn class_codes() -> Vec<ClassCodes> {
    vec![
        ClassCodes {
            property: "grapheme_break",
            codes: codes(
                GraphemeBreak::ALL,
                GraphemeBreak::sys_name,
                GraphemeBreak::code,
            ),
            missing: GRAPHEME_BREAK_MISSING.code(),
        },
        ClassCodes {
            property: "indic_conjunct_break",
            codes: codes(
                IndicConjunctBreak::ALL,
                IndicConjunctBreak::sys_name,
                IndicConjunctBreak::code,
            ),
            missing: INDIC_CONJUNCT_BREAK_MISSING.code(),
        },
        ClassCodes {
            property: "east_asian_width",
            codes: codes(
                EastAsianWidth::ALL,
                EastAsianWidth::sys_name,
                EastAsianWidth::code,
            ),
            missing: EAST_ASIAN_WIDTH_MISSING.code(),
        },
    ]
}
