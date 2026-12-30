//! Which unit takes an archived root's place, what it is granted, and what it is offered; the library compiled from its own terms as a report prints them, and elaborated again with every table cleared; and what a test program's tail is judged at and calls.

use {
    super::*,
    crate::{test_support::*, tests::test_support::*, *},
    curios_abi::{TEST_REPORT, WireResults, WireReturn, WireType},
    curios_common::{Authored, Qualifier, RootKind, test_support::*},
    curios_core::{
        Build, Definition, Exhaustion, Free, Global, Intrinsic, Item, ItemRun, Places, Term,
    },
    curios_elab::{Error, Established, Preceding, Question, Reading, test_support::*},
    curios_lower::{PreparedText, UnitSource, into_core_unit, into_core_with_prelude},
    curios_prelude::{root_prefixes, with_prelude},
    curios_prelude_build::{std_directory, std_source},
    curios_surface::{
        DefSignature, Label, Overlay, ReaderPosition, RootSource, SYNTAX, Spellable, Spelling,
        SyntaxName, TopDef, TopItem, TopMod, build_rename, display_names, spell,
    },
    curios_unit::{Alongside, Predecessors, Unit, certify_declarations},
    std::{
        cell::RefCell,
        collections::{BTreeMap, BTreeSet},
        fs, io,
        path::{Path, PathBuf},
        rc::Rc,
    },
};

/// The same claim from a directory that is not the archive's tree — one nothing creates, so its guard has nothing to remove.
fn std_from_elsewhere() -> RootSource {
    let directory = Temporary::new("standard", "elsewhere");

    RootSource::mounted(
        "std",
        RootKind::Ordinary,
        directory.join("lib.crs"),
        directory.to_path_buf(),
    )
}

/// Each declaration of the standard library, lowered from its sources over the archived `/sys`, is held to its record and to its answers: asked again where only what its record names stands, every name it resolved answers as it did, and lowered where only what its doors answered stands, it lowers to what the library holds. What a recompile keeps of a declaration is what a whole lowering makes exactly where this holds (`PreparedText::census`).
#[test]
fn every_declaration_of_the_library_is_held_to_its_record_and_its_answers() {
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

        let departures = lowered.census(&predecessors.text(), &SYNTAX);

        assert!(departures.is_empty(), "{}", departures.join("\n"));
    });
}

/// No public declaration of the library is one the procedure that proves a bound alone names: each name it writes into a proof ([`EntailmentSyntax::targets`](curios_surface::EntailmentSyntax::targets)) is one a reader at a program's root reaches by no name, or one the library's own text names, its tests included. A law the procedure alone cites stands in a private module, `/std/Nat/linear` or `/std/Int/linear`; one an author cites too is a lemma of its subject.
#[test]
fn no_public_declaration_of_the_library_is_the_procedures_alone() {
    with_prelude(|prelude| {
        let [sys, _] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let predecessors = Predecessors::over(&roots);
        let source = std_source().tested();
        let unit = UnitSource::mounted(&source).seeing(vec![Qualifier::from(["sys"])]);
        let library =
            into_core_unit(&unit, &predecessors.text(), &SYNTAX, None).expect("the library lowers");
        // What the library's text names, read off each item as it was lowered, before any proof the procedure writes: an item naming itself names nothing.
        let named = library
            .core()
            .items
            .iter()
            .flat_map(|item| {
                let own = item.declared_names();
                item.reaches()
                    .into_iter()
                    .filter(move |name| !own.contains(name))
            })
            .collect::<BTreeSet<_>>();

        let text = Predecessors::over(prelude).text();
        let reader = into_core_with_prelude(
            &entrypoint_of("def probe: Type = Type;\n/std/print(\"\")\n"),
            &RootSource::none(),
            &text,
            &SYNTAX,
        )
        .unwrap_or_else(|error| panic!("the reader's program lowers: {}", error.format()));
        let spellings = reader.names.spellings(&text);
        let (island, owner) = (
            Qualifier::empty(),
            Global::Authored(Authored::from(["probe"])),
        );
        let alone = SYNTAX
            .entailment
            .targets(
                SYNTAX.equality,
                SYNTAX.conjunction,
                SYNTAX.eql,
                SYNTAX.proof,
            )
            .map(|name| Global::Authored(name.authored()))
            .filter(|name| spell(&spellings, &island, Some(&owner), name).is_some())
            .filter(|name| !named.contains(name))
            .map(|name| name.faithful().to_string())
            .collect::<Vec<_>>();

        assert!(
            alone.is_empty(),
            "public, and named by the procedure alone: {alone:?}"
        );
    });
}

/// A derived witness says nothing where a helper its derivation writes is refused. `/std/Spell/call`, which a derived `Spell` calls and no derived witness's text names, is made a `Nat` where it states a `Str`, and the library compiled over its archive reports that one refusal: an item is withheld where its lowered form reaches a refused name, a name an elaboration writes is no part of that form, and the witness that meets it unbound is the refusal's dependent as any other (`curios-elab`'s `Context::unbound_variable`).
#[test]
fn a_derived_witness_reports_nothing_where_a_helper_its_derivation_writes_is_refused() {
    let directory = std_directory();

    with_prelude(|prelude| {
        let [sys, std] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let path = directory.join("Spell.crs");
        let written = fs::read_to_string(&path).expect("an authored source");
        let text = written.replacen(
            "    Fmt/render(\"%(%)\")(head)(Str/join(args, \", \"));",
            "    0;",
            1,
        );
        assert_ne!(text, written, "the helper is written as the edit expects");
        let source = std_source().with_overlay(Overlay::of([(path, text)]));
        let unit = UnitSource::mounted(&source).seeing(vec![Qualifier::from(["sys"])]);

        let refused = recompiled_over(
            &Judging::default(),
            Predecessors::over(&roots),
            &unit,
            std,
            None,
        )
        .err()
        .expect("the library is refused");
        let report = String::from(refused);

        assert_eq!(report.matches("type mismatch").count(), 1, "{report}");
        assert!(!report.contains("is not in scope"), "{report}");
    });
}

/// `file` of the library with `written` replaced by `broken`.
fn replaced(file: &str, written: &str, broken: &str) -> (PathBuf, String) {
    let path = std_directory().join(file);
    let text = fs::read_to_string(&path).expect("an authored source");
    assert!(
        text.contains(written),
        "`{file}` is written as the edit expects"
    );

    (path, text.replacen(written, broken, 1))
}

/// `file` of the library with `added` at its end.
fn appended(file: &str, added: &str) -> (PathBuf, String) {
    let path = std_directory().join(file);
    let mut text = fs::read_to_string(&path).expect("an authored source");
    text.push_str(added);

    (path, text)
}

/// The library with the files of `edits` as they are given, compiled over its archive: what it is refused with.
fn refused_with(edits: impl IntoIterator<Item = (PathBuf, String)>) -> String {
    let source = std_source().with_overlay(Overlay::of(edits));

    with_prelude(|prelude| {
        let [sys, std] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let unit = UnitSource::mounted(&source).seeing(vec![Qualifier::from(["sys"])]);
        let refused = recompiled_over(
            &Judging::default(),
            Predecessors::over(&roots),
            &unit,
            std,
            None,
        )
        .err()
        .expect("the library is refused");

        String::from(refused)
    })
}

/// A mismatch beside a character whose type is still open is told whether or not `Char` is in hand: it shows the type the character would take, and `?` where `Char` was refused, which is told once beside it.
#[test]
fn a_mismatch_beside_an_open_character_is_told_where_char_is_refused() {
    let probe = "\ndef keep(@A: Type, x: A, y: {A, /std/Nat}) -> /std/Nat =>\n    0;\n\ndef probe: /std/Nat =\n    keep('a', true);\n";

    let whole = refused_with([appended("Box.crs", probe)]);
    assert!(
        whole.contains("type mismatch") && whole.contains("Char, "),
        "{whole}"
    );

    let refused = refused_with([
        replaced("Char.crs", "    code: Nat,", "    code: Missing,"),
        appended("Box.crs", probe),
    ]);
    assert_eq!(
        refused.matches("`Missing` is not in scope").count(),
        1,
        "{refused}"
    );
    assert!(
        refused.contains("type mismatch") && refused.contains("{?, "),
        "{refused}"
    );
}

/// What reads a refused declaration by a name its text does not write says nothing: an operator and a numeral read their concept so, and a character its structure. Each of the three is given a field of a type nothing declares: that is told once, and no reader is told of an operator, a declaration, a type or a witness for it, nor of a bound the refused operator's lemmas would prove.
#[test]
fn what_is_read_by_no_written_name_is_told_once_where_it_is_refused() {
    for (file, written, broken) in [
        (
            "ops.crs",
            "    add(A, A) -> A,",
            "    add(A, A) -> Missing,",
        ),
        (
            "ops/Number.crs",
            "    number(Nat) -> A,",
            "    number(Nat) -> Missing,",
        ),
        ("Char.crs", "    code: Nat,", "    code: Missing,"),
    ] {
        let report = refused_with([replaced(file, written, broken)]);

        assert_eq!(
            report.matches("`Missing` is not in scope").count(),
            1,
            "{file}: {report}"
        );
        for restated in [
            "undefined operator",
            "unknown declaration",
            "type mismatch",
            "no witness",
            "undischarged bound",
        ] {
            assert!(!report.contains(restated), "{file}: {restated}: {report}");
        }
    }
}

/// A refused lemma silences the bound whose own search asked for it and no other: beside `abs_at_least_negated` refused, which a bound about a magnitude is proved by, an arm left out and a bound about a natural are told as they are beside a mistake in no lemma, and the bound about a magnitude is not, which beside that mistake is proved.
#[test]
fn a_refused_lemma_silences_the_bound_that_asked_for_it_and_no_other() {
    let lemma =
        "pub def abs_at_least_negated(a: Int) -> Holds(+0 - a <= Int/of_nat(Int/abs(a))) =>";
    let refused = || {
        replaced(
            "Int/linear.crs",
            lemma,
            "pub def abs_at_least_negated(a: Int) -> Missing =>",
        )
    };
    let elsewhere = || appended("Box.crs", "\ndef _mistaken: Missing =\n    0;\n");
    let unmatched = || {
        appended(
            "Option.crs",
            "\ndef _unmatched(o: /std/Option(/std/Bool)) -> /std/Bool =>\n    match o | some(a) => a end;\n",
        )
    };
    let unbounded = || {
        appended(
            "Byte.crs",
            "\ndef _unbounded(a: /std/Nat) -> /std/Byte =>\n    of_nat(a);\n",
        )
    };
    let magnitude = || {
        appended(
            "Byte.crs",
            "\ndef _magnitude(a: /std/Int) -> /std/Bool/Holds(+0 - a <= /std/Int/of_nat(/std/Int/abs(a))) =>\n    /std/prove();\n",
        )
    };

    for (probe, told, silenced) in [
        (unmatched as fn() -> _, "missing arm", false),
        (unbounded, "undischarged bound", false),
        (magnitude, "undischarged bound", true),
    ] {
        let beside_the_lemma = refused_with([refused(), probe()]);
        assert_eq!(
            beside_the_lemma
                .matches("`Missing` is not in scope")
                .count(),
            1,
            "{beside_the_lemma}"
        );
        assert_eq!(
            !beside_the_lemma.contains(told),
            silenced,
            "{beside_the_lemma}"
        );

        let beside_another = refused_with([elsewhere(), probe()]);
        assert_eq!(!beside_another.contains(told), silenced, "{beside_another}");
    }
}

/// A lemma the parser could not read silences the bound that asked for it, as a refused one does, and no other.
#[test]
fn a_lemma_that_does_not_parse_silences_the_bound_that_asked_for_it_and_no_other() {
    for (claim, silenced) in [
        ("+0 - a <= /std/Int/of_nat(/std/Int/abs(a))", true),
        ("a <= +3", false),
    ] {
        let unread = replaced(
            "Int/linear.crs",
            "pub def abs_at_least_negated(a: Int) -> Holds(",
            "pub def abs_at_least_negated(a: Int) -> -> Holds(",
        );
        let asked = appended(
            "Byte.crs",
            &format!(
                "\ndef _asked(a: /std/Int) -> /std/Bool/Holds({claim}) =>\n    /std/prove();\n"
            ),
        );
        let told = refused_with([unread, asked]);

        assert!(told.contains("linear.crs"), "{told}");
        assert_eq!(
            !told.contains("undischarged bound"),
            silenced,
            "{claim}: {told}"
        );
    }
}

/// With nothing refused beneath it, an operator at a type of no witness is told.
#[test]
fn an_operator_of_no_witness_is_told_in_the_library() {
    let report = refused_with([appended(
        "Byte.crs",
        "\ndef _no_sum(a: /std/Bool) -> /std/Bool =>\n    a + a;\n",
    )]);

    assert!(
        report.contains("no witness") && report.contains("Add(Bool)"),
        "{report}"
    );
}

/// A proof asks for no lemma it has no use for, so an edit of one reaches only the declarations that have: `/std/Nat/log2/bounds` proves its bounds from the facts in scope, by the theorem their sum is proved by, and neither its bounds nor its facts hold a truncated subtraction or a magnitude.
#[test]
fn a_proof_that_reads_no_subtraction_and_no_magnitude_asks_for_no_lemma_of_either() {
    with_prelude(|prelude| {
        let [_, std] = prelude else {
            panic!("the prelude has two roots")
        };
        let name = Global::Authored(Authored::from(["std", "Nat", "log2", "bounds"]));
        let trace = std.traces().of(&name).expect("the declaration's trace");
        let asked = |lemma: SyntaxName| {
            let lemma = Global::Authored(lemma.authored());

            trace
                .asked()
                .iter()
                .any(|(question, _)| *question == Question::Signature(lemma))
        };
        let entailment = SYNTAX.entailment;

        assert!(asked(entailment.linear.whole), "it proves a bound by a sum");
        assert!(!asked(entailment.natural.add_back));
        assert!(!asked(entailment.integer.abs_at_least));
    });
}

/// A unit supplied whole under `prefix`, holding one declaration.
fn supplied(prefix: &str) -> RootSource {
    let mut modules = RootSource::supplied();
    modules.insert_root(
        prefix,
        RootKind::Ordinary,
        "pub def a : /std/Nat = 1;".parse().unwrap(),
    );

    modules
}

/// The name is the claim: a package named `std` takes the archived root's place wherever it is read from, and however it arrived.
#[test]
fn a_package_named_std_takes_the_archived_roots_place() {
    let roots = root_prefixes();
    for claim in [std_source(), std_from_elsewhere(), supplied("std")] {
        let index = stood_in_for(&roots, Some(&claim)).expect("a package named std");

        assert_eq!(index + 1, roots.len(), "the last root, /std");
        assert_eq!(roots[index], Qualifier::from(["std"]));
    }
}

#[test]
fn a_package_named_otherwise_takes_no_roots_place() {
    assert!(stood_in_for(&root_prefixes(), Some(&supplied("other"))).is_none());
    assert!(stood_in_for(&root_prefixes(), None).is_none());
}

/// Only the last root can be taken, since the roots after a withheld one were compiled against it: a claim on the compiler's own root, which nothing could name anyway, collides with it as any claim does.
#[test]
fn a_package_named_sys_collides_with_the_compilers_own_root() {
    assert!(stood_in_for(&root_prefixes(), Some(&supplied("sys"))).is_none());

    let error = compile_with_units(&[("sys", "pub def a : /std/Nat = 1;")], "0")
        .expect_err("the compiler's own root is in scope");

    assert!(error.contains("sys"), "unexpected error: {error}");
}

/// A unit after the first has predecessors the archived unit was never compiled against, so it is not the one that takes the root's place — and it collides, as any later claim does.
#[test]
fn only_the_first_unit_can_take_a_roots_place() {
    assert!(
        fold_sources(&[supplied("other"), std_source()])
            .iter()
            .all(|source| source.stand_in().is_none())
    );

    let error = compile_with_units(
        &[
            ("other", "pub def a : /std/Nat = 1;"),
            ("std", "pub def b : /std/Nat = 2;"),
        ],
        "0",
    )
    .expect_err("a package named std after another unit claims a root still in scope");

    assert!(error.contains("std"), "unexpected error: {error}");
}

#[test]
fn a_withheld_root_is_granted_the_roots_before_it() {
    let roots = root_prefixes();
    let prefixes = granted_in_place(&roots, roots.len() - 1, &std_source());

    assert!(prefixes.contains(&Qualifier::from(["sys"])));
}

/// Every unit of a fold whose first unit takes a root's place is compiled over the stand-in, and the first sees what the root could see: the sources a payload's probe and its filing name the units by are the ones the fold compiles, so a package named `std` is found where it was filed.
#[test]
fn a_folds_sources_carry_the_stand_in_its_first_unit_takes() {
    let units = [std_source(), supplied("other")];
    let sources = fold_sources(&units);
    let std = [Qualifier::from(["std"])];

    assert_eq!(sources[0].stand_in(), Some(&std[..]));
    assert_eq!(sources[1].stand_in(), Some(&std[..]));
    assert!(
        sources[0]
            .declared()
            .is_some_and(|declared| declared.contains(&Qualifier::from(["sys"])))
    );

    let units = [supplied("other")];
    assert_eq!(fold_sources(&units)[0].stand_in(), None);
}

/// The archived unit is offered to the unit taking its root's place and to no other, and the offer reaches the cache, which decides what becomes of it.
///
/// Read off what the cache was offered rather than off a compile over it, so the standard library is never recompiled here: the offer is made before a unit compiles, and a one-declaration `/std`, which does not, is refused only after it.
#[test]
fn the_withheld_root_is_offered_to_the_unit_taking_its_place() {
    struct Recording(RefCell<Vec<bool>>);

    impl Cache for Recording {
        fn get(&self, _: &UnitSource<'_>) -> Option<Unit> {
            None
        }

        fn baseline(&self, _: &UnitSource<'_>, offered: Option<&Unit>) -> Option<Earlier> {
            self.0.borrow_mut().push(offered.is_some());
            None
        }

        fn put(&self, _: &UnitSource<'_>, _: &Unit) -> io::Result<Took> {
            Ok(Took::Nowhere)
        }
    }

    for (claim, offered) in [("std", true), ("other", false)] {
        let units = [supplied(claim)];
        let recording = Recording(RefCell::new(Vec::new()));
        let _ = Fold::new(&Judging::default(), &units, Some(&recording))
            .units(&mut |_| {}, |_, _| Ok(()));

        assert_eq!(*recording.0.borrow(), [offered], "a unit claiming /{claim}");

        let recording = Recording(RefCell::new(Vec::new()));
        let _ = Fold::new(&Judging::default(), &[], Some(&recording)).unit(
            &supplied(claim),
            &mut |_| {},
            |_, _, _| Ok(()),
        );

        assert_eq!(
            *recording.0.borrow(),
            [offered],
            "a subject claiming /{claim}"
        );
    }
}

/// A fold plans what it compiles, once and whole: its scope, and the unit it compiles after the scope, so a reader's total never moves mid-run; a unit it only lowers is compiled no further, and is not planned.
#[test]
fn a_fold_plans_the_unit_it_compiles_after_its_scope_and_not_one_it_only_lowers() {
    let scope = [supplied("a")];
    let subject = supplied("b");
    let mut compiled = Vec::new();
    let mut lowered = Vec::new();

    Fold::new(&Judging::default(), &scope, None)
        .unit(
            &subject,
            &mut |progress| {
                if let Progress::Planned { units } = progress {
                    compiled.push(units);
                }
            },
            |_, _, _| Ok(()),
        )
        .map_err(String::from)
        .expect("both units compile");
    Fold::new(&Judging::default(), &scope, None)
        .lowered_unit(
            &subject,
            &mut |progress| {
                if let Progress::Planned { units } = progress {
                    lowered.push(units);
                }
            },
            |_, _| (),
        )
        .map_err(String::from)
        .expect("the scope compiles and the unit lowers");

    assert_eq!(compiled, [2], "the scope and the unit, planned once");
    assert_eq!(lowered, [1], "the scope alone");
}

/// Every authored source of the library with the module it is, by where it lies under the library's directory: `lib.crs` the root, `Nat/le.crs` the module `/std/Nat/le`. The library's own tests are units of their own and are left out.
fn library_files() -> Vec<(PathBuf, Qualifier, String)> {
    fn walk(directory: &Path, found: &mut Vec<PathBuf>) {
        let mut entries = fs::read_dir(directory)
            .expect("a directory of the library")
            .map(|entry| entry.expect("a directory entry").path())
            .collect::<Vec<_>>();
        entries.sort();
        for path in entries {
            if path.is_dir() {
                if path.file_name().is_some_and(|name| name != "tests") {
                    walk(&path, found);
                }
            } else if path.extension().is_some_and(|extension| extension == "crs") {
                found.push(path);
            }
        }
    }

    let directory = std_directory();
    let mut found = Vec::new();
    walk(&directory, &mut found);

    found
        .into_iter()
        .map(|path| {
            let relative = path
                .strip_prefix(&directory)
                .expect("a path under the library")
                .with_extension("");
            let segments = relative
                .components()
                .map(|component| component.as_os_str().to_string_lossy().into_owned())
                .collect::<Vec<_>>();
            let module = match segments.as_slice() {
                [root] if root == "lib" => Qualifier::from(["std"]),
                below => {
                    Qualifier::from(std::iter::once("std".to_string()).chain(below.iter().cloned()))
                }
            };
            let text = fs::read_to_string(&path).expect("an authored source");

            (path, module, text)
        })
        .collect()
}

/// Write after every `def` of `items`, the items of `module`, the `def`s `added` answers for it, those of a module written inline among them.
fn add_beside_each_def(
    items: &mut Vec<TopItem>,
    module: &Qualifier,
    added: &mut dyn FnMut(&Qualifier, &TopDef) -> Vec<TopDef>,
) {
    let mut index = 0;
    while index < items.len() {
        let beside = match &mut items[index] {
            TopItem::Def(definition) => added(module, definition),
            TopItem::Mod(TopMod {
                label,
                module: Some(inline),
                ..
            }) => {
                add_beside_each_def(&mut inline.items, &module.with(label.as_str()), added);
                Vec::new()
            }
            _ => Vec::new(),
        };
        let count = beside.len();
        items.splice(index + 1..index + 1, beside.into_iter().map(TopItem::Def));
        index += 1 + count;
    }
}

/// The declarations a refusal is of: each member's, wherever it is wrapped.
fn refused(error: &Error) -> BTreeSet<Global> {
    fn names(error: &Error, found: &mut BTreeSet<Global>) {
        match error {
            Error::InDeclaration { names, .. } => found.extend(names.iter().copied()),
            Error::Located { error, .. } | Error::InScope { error, .. } => names(error, found),
            _ => {}
        }
    }

    let mut found = BTreeSet::new();
    for member in error.each() {
        names(member, &mut found);
    }

    found
}

/// What a refusal says, to a length a failure is read at.
fn clipped(said: &str) -> String {
    said.chars().take(4000).collect()
}

/// The `def`s of the library the translation declines, each holding a form its module cannot write, under their reason and in the order of their names. A report raised in one shows the term as the compiler holds it.
const DECLINED: [&str; 7] = [
    // Matches on a value an arm around it already took: its last row is typed once, with nothing known of `head`, and stands in every arm that row reaches.
    "/std/Tui/Input/decode/flush",
    // Each holds a string past the length a report prints one whole.
    "/std/Cli/described",
    "/std/Cli/parse/switch_word",
    "/std/http/Request/host_of",
    "/std/http/Url/part",
    "/std/http/Url/registered_name",
    "/std/http/syntax/status_line",
];

/// The `def`s of the library that are refused as a report prints them, under their reason: none.
const REFUSED: [&str; 0] = [];

/// The `def`s of the library whose printed form elaborates and is not proved to be the `def`: none.
const UNPROVED: [&str; 0] = [];

/// The `def`s of the library whose printed form or whose proof elaboration accepts and the certifier refuses: none.
const UNCERTIFIED: [&str; 0] = [];

/// One `#[test]` per part the library is read back in, and the number of parts [`defs_in_runs`] cuts the library's `def`s into, declared from one list so the two cannot disagree.
macro_rules! read_back_in_parts {
    ($($part:ident),* $(,)?) => {
        const PARTS: &[&str] = &[$(stringify!($part)),*];

        $(
            #[test]
            fn $part() {
                let part = PARTS
                    .iter()
                    .position(|name| *name == stringify!($part))
                    .expect("a part is one of the list it is declared in");

                every_def_of_the_library_reads_back_as_a_report_prints_it(part);
            }
        )*
    };
}

read_back_in_parts! {
    the_first_part_of_the_library_reads_back,
    the_second_part_of_the_library_reads_back,
    the_third_part_of_the_library_reads_back,
    the_fourth_part_of_the_library_reads_back,
    the_fifth_part_of_the_library_reads_back,
    the_sixth_part_of_the_library_reads_back,
    the_seventh_part_of_the_library_reads_back,
    the_eighth_part_of_the_library_reads_back,
    the_ninth_part_of_the_library_reads_back,
    the_tenth_part_of_the_library_reads_back,
    the_eleventh_part_of_the_library_reads_back,
    the_twelfth_part_of_the_library_reads_back,
    the_thirteenth_part_of_the_library_reads_back,
    the_fourteenth_part_of_the_library_reads_back,
    the_fifteenth_part_of_the_library_reads_back,
    the_sixteenth_part_of_the_library_reads_back,
}

/// Each `def` of `trees` under the part it is read back in: the library's `def`s in the order of their files and of each file's items, cut into as many runs as there are parts, each as heavy as another to within one `def`. A `def` weighs what the read-back does with it, printing its elaborated type and body and elaborating them again, so it weighs the distinct nodes of those two, where a file's bytes say little of it: `/std/Map/internal/Node` is a tenth of the library's text and the most of its proofs. A run of neighbouring `def`s holds few files, so a part lowers, elaborates and walks over the archive little more than the files it writes beside; and the cut is made from the library as it stands, so the parts stay level as it grows.
fn defs_in_runs(
    trees: &[(&PathBuf, &Qualifier, curios_surface::Module)],
    definitions: &BTreeMap<Global, Definition>,
) -> BTreeMap<Global, usize> {
    let mut weighed = Vec::new();
    for (_, module, tree) in trees {
        add_beside_each_def(&mut tree.items.clone(), module, &mut |module, member| {
            let name = Global::Authored(module.declaring(member.label.as_str()));
            let weight = definitions.get(&name).map_or(1, |definition| {
                definition.type_.distinct_nodes() + definition.body.distinct_nodes()
            });
            weighed.push((name, weight));
            Vec::new()
        });
    }
    let total = weighed
        .iter()
        .map(|(_, weight)| weight)
        .sum::<usize>()
        .max(1);
    let mut before = 0;

    weighed
        .into_iter()
        .map(|(name, weight)| {
            let part = ((before + weight / 2) * PARTS.len() / total).min(PARTS.len() - 1);
            before += weight;
            (name, part)
        })
        .collect()
}

/// **A report's term reads back.** Beside every `def` of the library two declarations are written: its type and its body as a report raised in it prints them, and a proof by `Eq/refl()` that what those declare is the `def`. The files are lowered and elaborated as the library, over the archive, and the certifier walks what comes of it. So each printed term is accepted where its reader stands, and is the term it was printed from by the conversion of each checker, at the universe levels that checker is handed: a printed term states none, and elaboration solves for them. Of a recursion not shown to end, which has no value past its own item, the proof is of a copy: its text under another name, which calls the `def` and so is no recursion.
///
/// A `def` the translation declines, one naming what its module cannot among them, has nothing written beside it, and each is listed ([`DECLINED`]). One refused as printed, or whose proof is, is found by leaving it out and compiling again, so every `def` that does not read back is named, and not the first alone ([`REFUSED`], [`UNPROVED`]); and the proofs the certifier refuses are listed with the `def`s they are of ([`UNCERTIFIED`]).
///
/// **In parts, and once.** Read back whole the library is one test several times the length of any other, so it is read back a part at a time, its `def`s cut into runs of equal weight ([`defs_in_runs`]), a `#[test]` each ([`read_back_in_parts`]), and the parts run side by side; what a part writes beside its `def`s is elaborated over the archive, which keeps every declaration the source wrote. And a `def` listed as refused or as unproved is left out before the first compile, so a library nothing has changed in is elaborated once: the listed ones are then written alone, where what is refused of them is what is still to be listed.
fn every_def_of_the_library_reads_back_as_a_report_prints_it(part: usize) {
    let files = library_files();
    // Every file of the library, parsed once: a round writes beside the `def`s of a copy.
    let every = files
        .iter()
        .map(|(path, module, text)| {
            let tree = text
                .parse::<curios_surface::Module>()
                .unwrap_or_else(|error| panic!("{} parses: {error:?}", path.display()));

            (path, module, tree)
        })
        .collect::<Vec<_>>();

    with_prelude(|prelude| {
        let [sys, std] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let predecessors = Predecessors::over(&roots);
        let lexicons = predecessors.lexicons();
        let spellings = Rc::new(
            std.text()
                .expect("a program's unit holds its lowering")
                .spellings(&predecessors.text()),
        );
        let reading = Reading {
            declarations: std.core(),
            kept: None,
            scope: &lexicons,
            syntax: &SYNTAX,
            spellings: Some(&spellings),
            islands: std.text().map(PreparedText::islands),
            minted: None,
            anchors: &[],
        };
        // Made once: the library's own lexicon is what every reader of it is spelled by.
        let unplaced = reading.spelling();
        let definitions = std
            .core()
            .items
            .iter()
            .flat_map(Item::definitions)
            .map(|definition| (definition.name, definition))
            .collect::<BTreeMap<_, _>>();
        let own = defs_in_runs(&every, &definitions)
            .into_iter()
            .filter(|(_, at)| *at == part)
            .map(|(name, _)| name)
            .collect::<BTreeSet<Global>>();
        // This part's files: those holding a `def` of its own.
        let trees = every
            .iter()
            .filter(|(_, module, tree)| {
                let mut holds = false;
                add_beside_each_def(&mut tree.items.clone(), module, &mut |module, member| {
                    holds |=
                        own.contains(&Global::Authored(module.declaring(member.label.as_str())));
                    Vec::new()
                });
                holds
            })
            .cloned()
            .collect::<Vec<_>>();

        let parsed = |text: &str, owner: Global| {
            text.parse::<curios_surface::Term>()
                .unwrap_or_else(|error| {
                    panic!(
                        "a term written for {} parses:\n{text}\n{error:?}",
                        owner.faithful()
                    )
                })
        };
        // A term as a report raised in `owner` prints it, settled where its reader stands and read back as the tree it parses to: `None` where the translation declines it.
        // Its reader stands in the library, which its own laws are not read in: they are for the units after it.
        let without_laws = std.traces().classifications(|_| false, false);
        let established = Established::placed(&[
            sys.preceding(),
            Preceding {
                classifications: &without_laws,
                ..std.preceding()
            },
        ]);
        let written = |term: &Term, owner: Global| {
            let term = &written_for_reader(&established, SYNTAX, term);
            let spelling = unplaced.clone().for_reader(ReaderPosition {
                owner: Some(owner),
                witnesses: Rc::default(),
                locals: Rc::default(),
            });
            let rename = build_rename(&display_names(term), &spelling);
            let spelling = Rc::new(spelling.with_pretty_names(Rc::new(rename)));
            let printed = term.spelled(&spelling).to_string();

            (!spelling.declined()).then(|| parsed(&printed, owner))
        };

        // Every listed `def` is one the library defines, and this part answers for those of its own files.
        let listed = |list: &[&str]| {
            list.iter()
                .map(|name| {
                    *definitions
                        .keys()
                        .find(|defined| defined.faithful().to_string() == *name)
                        .unwrap_or_else(|| {
                            panic!("{name} is listed and is no `let` of the library")
                        })
                })
                .filter(|name| own.contains(name))
                .collect::<BTreeSet<_>>()
        };
        let seeded = listed(&REFUSED)
            .union(&listed(&UNPROVED))
            .copied()
            .collect::<BTreeSet<_>>();

        // One round: the library elaborated with the declarations written beside each `def` of this part that `taken` answers for.
        let round = |taken: &dyn Fn(&Global) -> bool| {
            // The `def` each added declaration stands beside, and whether it is the proof.
            let mut beside = BTreeMap::<Global, (Global, bool)>::new();
            let mut declined = BTreeSet::new();
            let overlay = trees
                .iter()
                .map(|(path, module, tree)| {
                    let mut tree = tree.clone();
                    add_beside_each_def(&mut tree.items, module, &mut |module, member| {
                        let label = member.label.as_str();
                        let name = Global::Authored(module.declaring(label));
                        let definition = definitions.get(&name).unwrap_or_else(|| {
                            panic!(
                                "the library defines {}, a `let` of its source",
                                name.faithful()
                            )
                        });
                        if !own.contains(&name) || !taken(&name) {
                            return Vec::new();
                        }
                        let (Some(type_), Some(body)) = (
                            written(&definition.type_, name),
                            written(&definition.body, name),
                        ) else {
                            declined.insert(name);
                            return Vec::new();
                        };

                        // Past its own item a recursion not shown to end has no value, so nothing shows it to be its printed form. Its text under another name calls the `def` where the `def` calls itself, as the printed form does: that copy is no recursion, unfolds, and is what the printed form is held to.
                        let copied = std
                            .traces()
                            .classified(&name)
                            .and_then(|classified| classified.totality)
                            .is_some_and(|totality| totality.is_unfounded())
                            .then(|| format!("{label}_as_written"));
                        let (printed, same) =
                            (format!("{label}_as_printed"), format!("{label}_reads_back"));
                        for (added, is_proof) in copied
                            .iter()
                            .map(|copied| (copied, false))
                            .chain([(&printed, false), (&same, true)])
                        {
                            let added = Global::Authored(module.declaring(added.as_str()));
                            assert!(
                                !definitions.contains_key(&added),
                                "the library declares {}, the name the sweep writes beside {}",
                                added.faithful(),
                                name.faithful()
                            );
                            beside.insert(added, (name, is_proof));
                        }
                        let held_to = copied.as_deref().unwrap_or(label);
                        let stated = parsed(&format!("/std/Eq/Eq()({held_to}, {printed})"), name);
                        let by = parsed("/std/Eq/refl()", name);
                        let declared = |label: String, type_, body| TopDef {
                            doc: None,
                            core: (),
                            vis_pub: false,
                            label: Label::from(label),
                            signature: DefSignature::Name { type_, body },
                        };
                        let mut added =
                            vec![declared(printed, type_, body), declared(same, stated, by)];
                        added.extend(copied.map(|copied| TopDef {
                            doc: None,
                            vis_pub: false,
                            label: Label::from(copied),
                            ..member.clone()
                        }));

                        added
                    });

                    ((*path).clone(), tree.printed(&SYNTAX).to_string())
                })
                .collect::<Vec<_>>();

            let source = std_source().with_overlay(Overlay::of(overlay));
            let unit = UnitSource::mounted(&source).seeing(vec![Qualifier::from(["sys"])]);
            let lowered = into_core_unit(
                &unit,
                &predecessors.text(),
                &SYNTAX,
                Some((
                    std.text().expect("a program's unit holds its lowering"),
                    true,
                )),
            )
            .unwrap_or_else(|error| {
                panic!(
                    "the library lowers with its printed terms beside it:\n{}",
                    error.format()
                )
            });
            let elaborated = elaborated_over(
                Tables::Kept,
                predecessors,
                std,
                &lowered,
                lowered.lowered_anew().expect("lowered over a baseline"),
            );

            (elaborated, beside, declined)
        };

        let mut refusals = Vec::new();
        let mut refused_as_printed = BTreeSet::<Global>::new();
        let mut unlike = BTreeSet::<Global>::new();
        // What a refused round says of the `def`s it wrote beside: those whose printed term is refused, and those whose proof alone is.
        let mut refused_of = |error: &Error, beside: &BTreeMap<Global, (Global, bool)>| {
            let failed = refused(error);
            let said = error
                .each()
                .map(|member| clipped(&member.faithful(&SYNTAX).to_string()))
                .collect::<Vec<_>>()
                .join("\n");
            let of = |proofs: bool| {
                failed
                    .iter()
                    .filter_map(|added| beside.get(added))
                    .filter(|(_, is_proof)| *is_proof == proofs)
                    .map(|(name, _)| *name)
                    .collect::<BTreeSet<_>>()
            };
            // A printed term that is refused takes its proof with it, and is no other term for that.
            let printed_refused = of(false);
            let proof_refused = of(true)
                .difference(&printed_refused)
                .copied()
                .collect::<BTreeSet<_>>();
            assert!(
                !(printed_refused.is_empty() && proof_refused.is_empty()),
                "the library is refused for nothing the sweep wrote:\n{said}"
            );
            refusals.push(said);
            refused_as_printed.extend(printed_refused.iter().copied());
            unlike.extend(proof_refused.iter().copied());

            printed_refused
                .union(&proof_refused)
                .copied()
                .collect::<BTreeSet<_>>()
        };

        // The listed `def`s are left out from the first round, and each round after it leaves out what the one before it was refused for, so the rounds end.
        let mut left_out = seeded.clone();
        let (recompiled, beside, declined) = loop {
            match round(&|name| !left_out.contains(name)) {
                (Ok(recompiled), beside, declined) => break (recompiled, beside, declined),
                (Err(error), beside, ..) => left_out.extend(refused_of(&error, &beside)),
            }
        };
        // The listed ones, written alone: what is refused of them is what the lists still hold truly.
        if !seeded.is_empty()
            && let (Err(error), beside, ..) = round(&|name| seeded.contains(name))
        {
            refused_of(&error, &beside);
        }

        // The certifier's own walk: a declaration the source wrote stands on the verdict filed with the archive, and each one written beside it is judged.
        let finished = &recompiled.declarations;
        let places = recompiled
            .recompiled
            .as_ref()
            .and_then(|over| over.places.clone())
            .unwrap_or_else(|| Places::of(finished));
        let globals = crate::globals(predecessors);
        let judging = Judging::default();
        let (judged, _) = certify_declarations(
            finished,
            judging.budget,
            judging.hearing(&SYNTAX),
            &globals,
            Some(
                Over {
                    baseline: std,
                    moved: &[false],
                    candidates: None,
                }
                .certified(&places),
            ),
            Alongside::default(),
        );

        let names = |names: &BTreeSet<Global>| {
            let mut names = names
                .iter()
                .map(|name| name.faithful().to_string())
                .collect::<Vec<_>>();
            names.sort();
            names
        };
        // A verdict is of a declaration written beside a `def`, the others standing on the archive's.
        let uncertified = judged
            .refusals()
            .iter()
            .filter_map(|verdict| beside.get(&verdict.name?))
            .map(|(name, _)| *name)
            .collect::<BTreeSet<_>>();
        // Everything the sweep found is said at once: a run costs the library over again.
        let mut found = Vec::new();
        let (known_refused, known_unproved, known_declined, known_uncertified) = (
            listed(&REFUSED),
            listed(&UNPROVED),
            listed(&DECLINED),
            listed(&UNCERTIFIED),
        );
        if refused_as_printed != known_refused || unlike != known_unproved {
            found.push(format!(
                "as printed, {:?} are refused, where {:?} are the `let`s of this part known to be, and {:?} are not proved the `let` they were printed from, where {:?} are known not to be:\n{}",
                names(&refused_as_printed),
                names(&known_refused),
                names(&unlike),
                names(&known_unproved),
                refusals.join("\n")
            ));
        }
        if declined != known_declined {
            found.push(format!(
                "the translation declines {:?}, and {:?} are the `let`s of this part it is known to",
                names(&declined),
                names(&known_declined)
            ));
        }
        if uncertified != known_uncertified || uncertified.len() != judged.refusals().len() {
            found.push(format!(
                "of the {} declarations written beside a `let` the certifier refuses {}, those of {:?}, where {:?} are the `let`s of this part known to be refused theirs:\n{}",
                beside.len(),
                judged.refusals().len(),
                names(&uncertified),
                names(&known_uncertified),
                judged
                    .refusals()
                    .iter()
                    .map(|verdict| {
                        format!(
                            "{}: {}",
                            verdict
                                .name
                                .map_or_else(String::new, |name| name.faithful().to_string()),
                            clipped(&verdict.error.rendered(&Spelling::new(&SYNTAX)))
                        )
                    })
                    .collect::<Vec<_>>()
                    .join("\n")
            ));
        }
        // An item the certifier states otherwise than elaboration did is judged at every recompile, and no record answers for it ([`curios_unit::Filed::owns`]). Asked of what this walk judged, which it holds both ways.
        match judged.accepted() {
            Some(accepted) => {
                let stated = &accepted.as_declarations().items;
                let otherwise = finished
                    .items
                    .places()
                    .map(|place| (place, finished.items.names(place)))
                    .filter(|(_, declared)| declared.iter().any(|name| beside.contains_key(name)))
                    .filter(|(place, _)| {
                        ItemRun::identity(&finished.items[*place])
                            != ItemRun::identity(&stated[*place])
                    })
                    .flat_map(|(_, declared)| declared)
                    .collect::<BTreeSet<_>>();
                if !otherwise.is_empty() {
                    found.push(format!(
                        "the certifier states otherwise than elaboration {:?}",
                        names(&otherwise)
                    ));
                }
            }
            None => found.push(
                "the certifier refuses something here, so what it states is held against nothing"
                    .to_owned(),
            ),
        }
        assert!(found.is_empty(), "{}", found.join("\n\n"));
    });
}

/// One `#[test]` per part the library is elaborated again in, and the number of parts its declarations are dealt to, declared from one list so the two cannot disagree.
macro_rules! cleared_in_parts {
    ($($part:ident),* $(,)?) => {
        const CLEARED_PARTS: &[&str] = &[$(stringify!($part)),*];

        $(
            #[test]
            fn $part() {
                let part = CLEARED_PARTS
                    .iter()
                    .position(|name| *name == stringify!($part))
                    .expect("a part is one of the list it is declared in");

                a_declaration_elaborates_alike_with_no_answer_kept(part);
            }
        )*
    };
}

cleared_in_parts! {
    the_first_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_second_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_third_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_fourth_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_fifth_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_sixth_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_seventh_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_eighth_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_ninth_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_tenth_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_eleventh_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_twelfth_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_thirteenth_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_fourteenth_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_fifteenth_part_of_the_library_elaborates_alike_with_no_answer_kept,
    the_sixteenth_part_of_the_library_elaborates_alike_with_no_answer_kept,
}

/// **How long the elaborator keeps an answer moves no module.** Each declaration of the library is elaborated again, alone, with every table cleared at every boundary ([`Tables::Cleared`]), where the rest stands on the archive, whose build kept each answer for as long as what it read stands; and it comes out as the archive holds it. One that comes out another way rests on an answer kept past something it read (`documentation/design/soundness/a-reduction-step-costs-what-it-builds.md`).
///
/// A hit spends nothing, so clearing spends no less and may spend a budget keeping does not. What it does so on is set aside, as `curios-prelude`'s `memo_parity_in` sets aside what the certifier without its memos exhausts on, and named on standard error, since nothing of it is held here.
///
/// **In parts**, a `#[test]` each, which run side by side: a part is every declaration so many on from its first, so that a module's dear ones, which stand together, are dealt to different parts.
fn a_declaration_elaborates_alike_with_no_answer_kept(part: usize) {
    with_prelude(|prelude| {
        let [sys, std] = prelude else {
            panic!("the prelude has two roots")
        };
        let roots = [*sys];
        let predecessors = Predecessors::over(&roots);
        let source = std_source();
        let unit = UnitSource::mounted(&source).seeing(vec![Qualifier::from(["sys"])]);
        let lowered =
            into_core_unit(&unit, &predecessors.text(), &SYNTAX, None).expect("the library lowers");

        let mut alike = 0usize;
        let mut set_aside = Vec::new();
        let mut found = Vec::new();
        let declared = declarations(lowered.core());
        for names in declared.iter().skip(part).step_by(CLEARED_PARTS.len()) {
            match elaborated_over(Tables::Cleared, predecessors, std, &lowered, names) {
                Ok(again) => {
                    let apart = differences(
                        (std.core(), std.traces()),
                        (&again.declarations, &again.traces),
                        names,
                    );
                    alike += usize::from(apart.is_empty());
                    found.extend(apart);
                }
                Err(error) if error.each().all(Exhaustion::is_exhausted) => set_aside.push(names),
                Err(error) => found.push(clipped(&error.faithful(&SYNTAX).to_string())),
            }
        }

        eprintln!("{alike} alike, {} set aside", set_aside.len());
        for name in set_aside.iter().flat_map(|names| names.iter()) {
            eprintln!("  set aside: {}", name.faithful());
        }
        assert!(found.is_empty(), "{}", found.join("\n"));
        assert!(
            alike > 0,
            "all {} declarations of the part spent their budget, so none is held to the archive",
            set_aside.len()
        );
    });
}

/// A test program's tail is judged as a function of the call its runner answers, at the type both checkers read off the row, so neither is shown the call; the program built of it is one that calls the row, at the signature each runner answers.
#[test]
fn a_test_tail_is_a_function_of_the_row_its_runner_answers() {
    let entrypoint = "use /std/{Test}\ntest holds => Test/pure(());\n()"
        .parse::<curios_surface::Entrypoint>()
        .expect("the program parses");
    let mut judged = None;
    let program = Fold::new(&Judging::default(), &[], None)
        .tests(
            &entrypoint,
            &RootSource::none().tested(),
            vec![Qualifier::empty()],
            &mut |stage| {
                if let Stage::CoreElab(program, _) = stage {
                    judged = program.entrypoint.type_.clone();
                }
            },
            &mut |_| {},
        )
        .expect("the test program compiles");

    let performed = Term::intrinsic(Intrinsic::io_type(Term::tuple_type_unit()));
    let bytes = Term::intrinsic(Intrinsic::BytesType);
    let call = Term::func_type([(Free::local(0, None), bytes)], performed.clone());
    assert_eq!(
        judged,
        Some(Term::func_type([(Free::local(0, None), call)], performed))
    );

    let (_, foreigns) = program.compiled.expect("a scheduled test is built");
    let row = foreigns
        .get(TEST_REPORT)
        .expect("the program calls the row its runner answers");
    assert_eq!(row.signature().params, [WireType::Bytes]);
    assert_eq!(
        row.signature().returns,
        WireReturn::Answers(WireResults::none())
    );
}

/// An edit that finds nothing to change would have the bench measure the library as it stands, and say nothing of it.
#[test]
fn each_edit_the_bench_measures_changes_the_file_it_names() {
    for Edit { label, file, edit } in edits() {
        let written =
            fs::read_to_string(std_directory().join(file)).expect("the library's file reads");

        assert_ne!(edit(&written), written, "{label}");
    }
}

/// The hub's respelling is stored otherwise than the body it replaces, which is what has the declarations that unfolded that body elaborated again: one the elaborator folds back would have the bench measure an edit that reaches nothing. The body stated twice is stored alike, so what differs is the respelling.
#[test]
fn the_body_the_bench_respells_is_stored_otherwise() {
    let [_, Edit { file, edit, .. }] = edits();
    let written = fs::read_to_string(std_directory().join(file)).expect("the library's file reads");
    let body = |text: &str| {
        let (_, after) = text
            .split_once("pub def not(b: Bool) -> Bool =>")
            .expect("the file declares `/std/Bool/not`");
        let (body, _) = after.split_once(';').expect("the declaration ends");

        body.trim().to_string()
    };
    let (plain, respelled) = (body(&written), body(&edit(&written)));
    let unit = unit_of(&format!(
        "use /std/{{Bool}}\n\
         pub def written(b: Bool) -> Bool => {plain};\n\
         pub def again(b: Bool) -> Bool => {plain};\n\
         pub def respelled(b: Bool) -> Bool => {respelled};\n"
    ));
    let stored = |name: &str| {
        unit.core()
            .items
            .iter()
            .flat_map(Item::definitions)
            .find(|definition| definition.name.faithful().to_string() == name)
            .expect("the unit declares it")
            .body
    };

    assert!(stored("/lib/written").equal_as_spelled(&stored("/lib/again")));
    assert!(!stored("/lib/written").equal_as_spelled(&stored("/lib/respelled")));
}
