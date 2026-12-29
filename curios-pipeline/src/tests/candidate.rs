//! How a recompile takes a declaration's elaboration from a candidate a cabinet holds: found by what the declaration was lowered to, and taken where every answer it was given stands and every part it read digests as it did.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_common::{Authored, Candidates, Digest, Facet, fill},
    curios_core::{Global, ItemRun},
    curios_elab::{declaration_input, lowered_digest},
    curios_lower::UnitSource,
    curios_prelude::with_prelude,
    curios_surface::SYNTAX,
    curios_unit::{Predecessors, Unit, Verdict},
};

/// `source` compiled as the unit `/lib` over `baseline`, against the prelude, taking what it can from `cabinet`.
fn recompile_from(source: &str, baseline: &Unit, cabinet: &Filings) -> Unit {
    compiled_from(source, Some((baseline, cabinet))).expect("the unit compiles over its baseline")
}

/// `source` compiled as the unit `/lib` against the prelude, or refused: over a baseline and taking what it can from a cabinet, where `over` holds them, and whole otherwise.
fn compiled_from(source: &str, over: Option<(&Unit, &Filings)>) -> Result<Unit, String> {
    let modules = mounted("lib", source);

    with_prelude(|prelude| {
        let moved = vec![false; prelude.len()];

        compile_unit(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &UnitSource::mounted(&modules),
            over.map(|(baseline, cabinet)| Over {
                baseline,
                moved: &moved,
                candidates: Some(cabinet),
            }),
            &|_| {},
            Telling::default(),
        )
    })
    .map_err(String::from)
}

/// The name `/lib/<name>`.
fn named(name: &str) -> Global {
    Global::Authored(Authored::from(["lib", name]))
}

/// The identity of the elaborated item `unit` declares `name` by.
fn identity(unit: &Unit, name: &str) -> Digest {
    let place = unit
        .places()
        .place(&named(name))
        .expect("the unit declares the name");

    ItemRun::identity(&unit.core().items[place.item()]).expect("an item archives")
}

/// The digest of the erased form `unit` holds for the item declaring `name`.
fn form(unit: &Unit, name: &str) -> Digest {
    let place = unit
        .places()
        .place(&named(name))
        .expect("the unit declares the name")
        .item();
    let at = unit
        .core()
        .items
        .places()
        .position(|held| held == place)
        .expect("the unit holds the item");

    unit.erased()
        .items_blobs()
        .expect("an erased form archives")[at]
        .digest
}

/// What the declaration `unit` lowered as `name` was made from, as a candidate is found by.
fn input(unit: &Unit, name: &str) -> Digest {
    let (lowered, places) = (
        unit.text()
            .expect("a program's unit holds its lowering")
            .core(),
        unit.text()
            .expect("a program's unit holds its lowering")
            .places(),
    );
    let declaration = places
        .declaration(&named(name))
        .expect("the unit declares the name");

    declaration_input([lowered_digest(lowered, declaration).expect("a lowered item archives")])
}

const FIRST: &str = "use /std/{Nat}\n\npub def base: Nat = 1;\n\npub def next: Nat = base;\n";

const EDITED: &str = "use /std/{Nat}\n\npub def base: Nat = 2;\n\npub def next: Nat = base;\n";

/// A type put back as it was beside another edit is taken from the cabinet with its entry registered, an inductive's, a structure's and a concept's alike: the declaration differs from the baseline's, so it is not kept, and nothing elaborates it.
#[test]
fn a_type_put_back_beside_another_edit_is_taken_from_the_cabinet() {
    for (declared, changed) in [
        (
            "pub induct T: pub Type | a(n: Nat) | b(n: Nat) end",
            "pub induct T: pub Type | a(n: Nat) | c(n: Nat) end",
        ),
        (
            "pub struct T: pub Type { a: Nat, b: Nat }",
            "pub struct T: pub Type { a: Nat, c: Nat }",
        ),
        (
            "pub concept T(A: Type): pub Type { a: Nat, b: Nat }",
            "pub concept T(A: Type): pub Type { a: Nat, c: Nat }",
        ),
    ] {
        let source = |declaration: &str, value: &str| {
            fill!(
                "use /std/{Nat}\n\n${declaration}\n\npub def base: Nat = ${value};\n",
                declaration,
                value
            )
        };
        let first = unit_of(&source(declared, "1"));
        let mut cabinet = Filings::default();
        cabinet.file(&first);
        let edited = recompile_over(&source(changed, "1"), &first).expect("the edit compiles");
        cabinet.file(&edited);

        let back = recompile_from(&source(declared, "2"), &edited, &cabinet);

        assert_stored_alike(&unit_of(&source(declared, "2")), &back);
        assert!(
            cabinet.read().contains(&identity(&first, "T")),
            "{declared}"
        );
    }
}

/// What names a type put back as it was, changed in the same edit, is judged over the names the type makes: its verdict is taken from the cabinet, and its constructors, its former and its fields are there for the judgment of what names them.
#[test]
fn what_names_a_type_taken_from_the_cabinet_is_judged_over_its_names() {
    let judged = |declared: &str, changed: &str, used: fn(&str) -> String| {
        let source = |declaration: &str, used: &str| {
            fill!(
                "use /std/{Nat}\n\n${declaration}\n\n${used}\n",
                declaration,
                used
            )
        };
        let other = "pub def base: Nat = 1;";
        let first = unit_of(&source(declared, &used("1")));
        let mut cabinet = Filings::default();
        cabinet.file(&first);
        let edited = recompile_over(&source(changed, other), &first).expect("the edit compiles");
        cabinet.file(&edited);

        let back = recompile_from(&source(declared, &used("2")), &edited, &cabinet);

        assert_stored_alike(&unit_of(&source(declared, &used("2"))), &back);
    };

    judged(
        "pub induct T: pub Type | a() | b(Nat) end",
        "pub induct T: pub Type | a() | c(Nat) end",
        |value| {
            fill!(
                "pub def up(t: T) -> T => match t | a() => T/b(${value}) | b(n) => T/b(n + 1) end;",
                value
            )
        },
    );
    judged(
        "pub struct T: pub Type { a: Nat, b: Nat }",
        "pub struct T: pub Type { a: Nat, c: Nat }",
        |value| {
            fill!(
                "pub def up(t: T) -> T => T{ a = t.b, b = ${value} };",
                value
            )
        },
    );
    judged(
        "pub induct T(A: Type): pub Type | a(A) end",
        "pub induct T(A: Type): pub Type | c(A) end",
        |value| {
            fill!(
                "pub def of(F: (Type) -> Type) -> Type => F(Nat);\npub def up(t: of(T)) -> Nat => match t | a(n) => n + ${value} end;",
                value
            )
        },
    );
}

/// What a cabinet names the verdict on the declaration `unit` calls `name` by.
fn verdict(unit: &Unit, name: &str) -> Digest {
    let keyed = unit
        .certification()
        .keyed(&named(name))
        .expect("the record covers it");

    Verdict::name(&Digest::from_bytes(keyed.item))
}

/// An edit undone elaborates, erases and judges nothing: the declaration it made again is lowered as it was first and every part and binding read stands, so its item is read out of the cabinet, then its erased form and the one of the declaration that read its value, and its verdict is a record the cabinet holds, complete before the unit is filed; the unit comes out as a whole compile of the first text.
#[test]
fn an_edit_undone_takes_what_it_made_from_the_cabinet() {
    let first = unit_of(FIRST);
    let mut cabinet = Filings::default();
    cabinet.file(&first);
    let edited = recompile_over(EDITED, &first).expect("the edit compiles");
    cabinet.file(&edited);

    let undone = recompile_from(FIRST, &edited, &cabinet);

    assert_stored_alike(&first, &undone);
    assert_eq!(
        cabinet.read(),
        vec![
            identity(&first, "base"),
            verdict(&first, "base"),
            verdict(&first, "next"),
            form(&first, "base"),
            form(&first, "next")
        ]
    );
}

/// A recursion is filed whole and taken whole: an edit of one member undone finds what the two were made into, by what both were lowered to, and elaborates neither.
#[test]
fn a_recursion_put_back_is_taken_from_the_cabinet() {
    let pair = |base: &str| {
        fill!(
            "use /std/{Nat, Bool}

pub def odd(n: Nat) -> Bool => match n | 0 => false | p + 1 => even(p) end;

pub def even(n: Nat) -> Bool => match n | 0 => ${base} | p + 1 => odd(p) end;
",
            base
        )
    };
    let first = unit_of(&pair("true"));
    let mut cabinet = Filings::default();
    cabinet.file(&first);
    let edited = recompile_over(&pair("true || false"), &first).expect("the edit compiles");
    cabinet.file(&edited);

    let undone = recompile_from(&pair("true"), &edited, &cabinet);

    assert_stored_alike(&first, &undone);
    assert!(
        cabinet.read().contains(&identity(&first, "even")),
        "the pair is taken from the cabinet"
    );
}

/// A declaration whose hypothesis `p` only the proof `prove` stands for reads.
const PROVED: &str = "use /std/{Nat, prove}
use /std/Bool/{Holds}

pub def below(i: Nat, n: Nat, p: Holds(i < n)) -> Holds(i <= n) => prove();
";

/// A declaration a recompile takes from a cabinet keeps what its proofs read: the record the cabinet held carries its binder lints as they were decided, so no lint tells of `p`, as none does in a whole compile, with nothing elaborated.
#[test]
fn a_declaration_taken_from_the_cabinet_keeps_what_its_proofs_read() {
    let first = unit_of(PROVED);
    assert!(
        unused_binders(&first).is_empty(),
        "`p` is read by the proof `prove` stands for"
    );
    let mut cabinet = Filings::default();
    cabinet.file(&first);
    let respelled = PROVED.replace(
        "n: Nat, p: Holds(i < n)) -> Holds(i <= n)",
        "m: Nat, p: Holds(i < m)) -> Holds(i <= m)",
    );
    let edited = recompile_over(&respelled, &first).expect("the edit compiles");
    cabinet.file(&edited);

    let undone = recompile_from(PROVED, &edited, &cabinet);

    assert!(
        cabinet.read().contains(&identity(&first, "below")),
        "`below` is taken from the cabinet"
    );
    assert!(unused_binders(&undone).is_empty());
}

const ALIASED: &str =
    "use /std/{Int, Nat}\n\npub def Number: Type = Nat;\n\npub def one: Number = 1;\n";

const RESPELLED: &str =
    "use /std/{Int, Nat}\n\npub def Number: Type = Nat;\n\npub def one: Number = 0 + 1;\n";

const RETYPED: &str =
    "use /std/{Int, Nat}\n\npub def Number: Type = Int;\n\npub def one: Number = 1;\n";

/// A candidate whose reads moved is passed over: the declaration is lowered as it was first, so the cabinet holds a candidate of it, but what it read of the alias is another body now, so it is elaborated, as a whole compile elaborates it.
#[test]
fn a_candidate_that_read_a_part_since_moved_is_passed_over() {
    let first = unit_of(ALIASED);
    let mut cabinet = Filings::default();
    cabinet.file(&first);
    let respelled = recompile_over(RESPELLED, &first).expect("the respelling compiles");
    cabinet.file(&respelled);

    let retyped = recompile_from(RETYPED, &respelled, &cabinet);

    assert_eq!(
        cabinet
            .candidates(Facet::Elaboration, &input(&retyped, "one"))
            .len(),
        1,
        "the cabinet holds what the first text's declaration was made into"
    );
    assert_stored_alike(&unit_of(RETYPED), &retyped);
    assert!(cabinet.read().is_empty());
}

/// A library whose `longs` calls `items`, the parameter of `items` named `s` as `longs`' own is.
const ROWS: &str = "use /std/{Str, List}

pub struct Item: pub Type {
    name: Str,
}

pub def items(s: Str) -> List(Item) =>
    [Item { name = s }];

pub struct Row: pub Type {
    item: Item,
    aliases: List(Item),
}

pub def longs(r: Row, s: Str) -> Row =>
    Row { ..r, aliases = [..r.aliases, ..items(s)] };
";

/// A binder renamed over a filed baseline is filed as the edited text's whole compile is: a name is no part of a term's value, so the certifier holds the renamed item's terms the baseline's, and it is part of what a record names its item by and digests each part read under, so the item is judged again with what read it, and no record of the text before the edit is kept. The baseline is one a filing completed and a cabinet restored, whose records name the first text's items.
#[test]
fn a_binder_renamed_over_a_filed_baseline_is_stored_as_its_whole_compile() {
    let renamed = ROWS
        .replace("items(s: Str)", "items(t: Str)")
        .replace("name = s }", "name = t }");
    let first = unit_of(ROWS);
    let mut cabinet = Filings::default();
    cabinet.file(&first);
    let kept = restored(&first);

    let over = recompile_over(&renamed, &kept).expect("the rename compiles");

    assert_stored_alike(&unit_of(&renamed), &over);
}

/// A definition taken from the cabinet hands a kept structure's former on as one published from the baseline does: what reads it and takes its value apart finds the record published.
#[test]
fn a_definition_taken_from_the_cabinet_publishes_the_kept_structure_it_names() {
    let source = |fst: &str, read: &str| {
        fill!(
            "use /std/{Nat}\n\npub struct Pair: pub Type { fst: Nat, snd: Nat }\n\npub def made: Pair = Pair { fst = ${fst}, snd = 2 };\n\npub def read: Nat = ${read};\n",
            fst,
            read
        )
    };
    let first = unit_of(&source("1", "7"));
    let mut cabinet = Filings::default();
    cabinet.file(&first);
    let edited = recompile_over(&source("3", "7"), &first).expect("the edit compiles");
    cabinet.file(&edited);
    let apart = "match made | Pair { fst, snd } => fst + snd end";

    let back = recompile_from(&source("1", apart), &edited, &cabinet);

    assert_stored_alike(&unit_of(&source("1", apart)), &back);
    assert!(cabinet.read().contains(&identity(&first, "made")));
}

/// Two members of a recursion that change names leave each term of the recursion as it was, and what read one by its name now reads the other: `same` was resolved at the `Eql` of `Nat`, which `T(0)` was, and is elaborated again at `Bool`'s, though the cabinet holds a candidate of it.
#[test]
fn a_candidate_that_read_a_member_that_changed_places_is_passed_over() {
    let source = |zero: &str, other: &str| {
        fill!(
            "use /std/{Nat, Bool}\n\npub def ${zero}(n: Nat) -> Type => match n | 0 => Nat | k + 1 => ${other}(k) end;\n\npub def ${other}(n: Nat) -> Type => match n | 0 => Bool | k + 1 => ${zero}(k) end;\n\npub def same(a: T(0), b: T(0)) -> Bool => a == b;\n",
            zero,
            other
        )
    };
    let first = unit_of(&source("T", "U"));
    let mut cabinet = Filings::default();
    cabinet.file(&first);

    let turned = recompile_from(&source("U", "T"), &first, &cabinet);

    assert_eq!(
        cabinet
            .candidates(Facet::Elaboration, &input(&turned, "same"))
            .len(),
        1,
        "the cabinet holds what the first text's declaration was made into"
    );
    assert_stored_alike(&unit_of(&source("U", "T")), &turned);
}

/// A proof of what a member computed is refused once the member changed places, over a cabinet that holds it proved, and refused as a whole compile refuses it: `even(0)` is `false` where the two names are turned.
#[test]
fn a_proof_over_a_member_that_changed_places_is_refused_as_a_whole_compile_refuses_it() {
    let source = |holds: &str, fails: &str| {
        fill!(
            "use /std/{Nat, Bool, Eq}\n\npub def ${holds}(n: Nat) -> Bool => match n | 0 => true | k + 1 => ${fails}(k) end;\n\npub def ${fails}(n: Nat) -> Bool => match n | 0 => false | k + 1 => ${holds}(k) end;\n\npub def proved: Eq()(even(0), true) = Eq/refl();\n",
            holds,
            fails
        )
    };
    let first = unit_of(&source("even", "odd"));
    let mut cabinet = Filings::default();
    cabinet.file(&first);
    let turned = source("odd", "even");
    let refused = |over| {
        compiled_from(&turned, over)
            .map(|_| ())
            .expect_err("`even(0)` is `false`")
    };

    assert_eq!(refused(Some((&first, &cabinet))), refused(None));
}
