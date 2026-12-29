//! One unit compiled over a baseline after an edit elsewhere: another file of the unit, or a dependency respelled, moved or given another body, and what the unit records of it.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_common::fill,
    curios_core::{DEFAULT_BUDGET, Declarations},
    curios_prelude::with_prelude,
    curios_unit::{Predecessors, Unit},
    std::fs,
};

/// A library of five files: `a` reads `x` through the export `b` makes of `c`'s, beside a declaration that reads nothing and an import nothing reads.
const FILES: [(&str, &str); 5] = [
    ("lib.crs", "pub mod a\npub mod b\npub mod c\npub mod d\n"),
    (
        "a.crs",
        "use /std/{Nat, Bool}\n\npub def y: Nat = /lib/b/x;\n\npub def z: Nat = 3;\n",
    ),
    ("b.crs", "pub use /lib/c/{x}\n"),
    ("c.crs", "pub def x: /std/Nat = 1;\n"),
    ("d.crs", "pub def x: /std/Nat = 2;\n"),
];

/// A file no edit touched is read as the text the baseline read and is not parsed, until a declaration of it is lowered again: `y` wrote a path through an export another file moved. The baseline is a stored unit restored, which holds what each file declared in a source of its own, and the unit is stored as the whole compile of the edited files stores it — the standing file's lint with it, placed in the file as it was read.
#[test]
fn a_standing_files_declaration_is_lowered_again_where_another_files_edit_moves_a_name_it_wrote() {
    let (directory, modules) = written_files("standing-file", &FILES);
    let compiled = compile_modules(&modules).expect("the unit compiles");
    let baseline = restored(&compiled);

    fs::write(directory.join("b.crs"), "pub use /lib/d/{x}\n").expect("a fixture is rewritten");
    let incremental = recompile_modules(&read_from("lib", &directory), &baseline).unwrap();
    let whole = compile_modules(&read_from("lib", &directory)).unwrap();

    assert!(
        !keeps_lowered(&baseline, &incremental, "y"),
        "a declaration whose name resolves elsewhere kept the lowering that named the other"
    );
    assert!(
        keeps_lowered(&baseline, &incremental, "z"),
        "a declaration that read nothing the edit moved was lowered again"
    );
    let placed = incremental
        .lints()
        .iter()
        .map(|lint| {
            let report = lint.report(&[incremental
                .text()
                .expect("a program's unit holds its lowering")
                .anchors()]);
            let span = report.span().expect("a lint is placed");

            span.source.file().expect("in a file").to_path_buf()
        })
        .collect::<Vec<_>>();
    assert_eq!(
        placed,
        [directory.join("a.crs")],
        "the import nothing reads is reported in the file it is written in"
    );
    assert_declarations_agree(whole.core(), incremental.core());
    assert_stored_alike(&whole, &incremental);
}

/// A file no edit reached keeps every lowering it holds without asking any, and still says what its declarations read: `d` respelled moves no binding anything reads, so `y` and `z` are kept unasked, the import of `Nat` they read is used, the import of `Bool` nothing reads is the one finding, and the unit is stored as the whole compile stores it.
#[test]
fn a_file_no_edit_reached_keeps_what_its_declarations_read_without_asking_them() {
    let (directory, modules) = written_files("unreached-file", &FILES);
    let compiled = compile_modules(&modules).expect("the unit compiles");
    let baseline = restored(&compiled);

    fs::write(directory.join("d.crs"), "pub def x: /std/Nat = 3;\n")
        .expect("a fixture is rewritten");
    let incremental = recompile_modules(&read_from("lib", &directory), &baseline).unwrap();
    let whole = compile_modules(&read_from("lib", &directory)).unwrap();

    for name in ["y", "z"] {
        assert!(
            keeps_lowered(&baseline, &incremental, name),
            "{name} was lowered again"
        );
    }
    assert_eq!(
        incremental.lints().len(),
        1,
        "the import nothing reads is the one finding"
    );
    assert_stored_alike(&whole, &incremental);
}

/// `/lib/ask`, declared by `ask`, and what reads it: `asked` a call of it at its type alone, `same` the equation of a call with itself, and `unrelated` nothing of it.
fn asking(ask: &str) -> String {
    fill!(
        "use /std/{Nat, Eq, Io}

${ask}

pub def asked: Io(Nat) = ask(2);

pub def same: Eq()(ask(1), ask(1)) = Eq/refl();

pub def unrelated: Nat = 7;
",
        ask
    )
}

/// A `foreign`, and a `def` at the type the `foreign` has, which unfolds.
const ASKED_OF_A_HOST: &str = "pub foreign ask(Nat) -> Nat;";
const ANSWERED_HERE: &str = "pub def ask(n: Nat) -> Io(Nat) => Io/pure(n);";

/// A name that stops or starts unfolding under one type is read again by whatever asked what it unfolds to, though no signature moved: a unit is stored as a whole compile stores it, whichever of a `foreign` and a `def` the edit puts in the other's place, and what reads neither is kept.
#[test]
fn a_foreign_and_a_def_of_one_type_put_in_each_others_place_are_read_as_what_they_are() {
    for (before, after) in [
        (ANSWERED_HERE, ASKED_OF_A_HOST),
        (ASKED_OF_A_HOST, ANSWERED_HERE),
    ] {
        let baseline = unit_of(&asking(before));
        let incremental = recompile_over(&asking(after), &baseline).unwrap();

        assert!(reuses_body(&baseline, &incremental, "unrelated"), "{after}");
        assert_stored_alike(&unit_of(&asking(after)), &incremental);
    }
}

/// The same of a name another unit declares: `/dep`'s `ask` is a `foreign` where it was a `def` at the type the `foreign` has, or the other way, and `/lib`, which reads it as it did, is stored as a whole compile after the same `/dep` stores it.
#[test]
fn a_dependencys_foreign_and_def_put_in_each_others_place_are_read_as_what_they_are() {
    let dependency = |ask: &str| fill!("use /std/{Nat, Io}\n\n${ask}\n", ask);
    let dependent = "use /std/{Nat, Eq, Io}
use /dep/{ask}

pub def asked: Io(Nat) = ask(2);

pub def same: Eq()(ask(1), ask(1)) = Eq/refl();

pub def unrelated: Nat = 7;
";
    for (before, after) in [
        (ANSWERED_HERE, ASKED_OF_A_HOST),
        (ASKED_OF_A_HOST, ANSWERED_HERE),
    ] {
        let baseline = unit_after(
            "lib",
            dependent,
            &[&unit_after("dep", &dependency(before), &[])],
        );
        let moved = unit_after("dep", &dependency(after), &[]);
        let incremental = recompile_after("lib", dependent, &baseline, &[&moved], &[true]);

        assert!(reuses_body(&baseline, &incremental, "unrelated"), "{after}");
        assert_stored_alike(&unit_after("lib", dependent, &[&moved]), &incremental);
    }
}

/// What a declaration was accepted for through what a `def` unfolds to does not stand once the name is a `foreign`: `settled` equates a call with what the `def` answers, and is refused over the baseline that accepted it as a whole compile refuses it.
#[test]
fn an_equation_through_a_def_is_refused_once_the_name_is_a_foreign() {
    let settling = |ask: &str| {
        let ask = asking(ask);
        fill!(
            "${ask}
pub def settled: Eq()(ask(1), Io/pure(1)) = Eq/refl();
",
            ask
        )
    };
    let baseline = unit_of(&settling(ANSWERED_HERE));
    let (_guard, edited) = written("lib", &settling(ASKED_OF_A_HOST));

    let Err(incremental) = recompile_modules(&edited, &baseline) else {
        panic!("a call of a `foreign` is no value of the program's");
    };
    let Err(whole) = compile_modules(&edited) else {
        panic!("a call of a `foreign` is no value of the program's");
    };

    assert!(whole.contains("settled"), "{whole}");
    assert_eq!(incremental, whole);
}

/// A unit `/dep` and a unit `/lib` after it: `twice` and `bound` read a signature of `/dep`, `two` unfolds `double`, and `unrelated` reads nothing of it.
const DEPENDENCY: &str = "use /std/{Nat}

pub def double(n: Nat) -> Nat => n + n;

pub def limit: Nat = 4;
";

const DEPENDENT: &str = "use /std/{Nat, Eq}
use /dep/{double, limit}

pub def twice: Nat = double(2);

pub def two: Eq()(double(1), 2) = Eq/refl();

pub def bound: Nat = limit;

pub def unrelated: Nat = 7;
";

/// `/lib` compiled over its baseline after `/dep` was edited to `edited`, beside the baseline and a whole compile after the same `/dep`.
fn after_an_edited_dependency(edited: &str) -> (Unit, Unit, Unit) {
    let dependency = unit_after("dep", DEPENDENCY, &[]);
    let baseline = unit_after("lib", DEPENDENT, &[&dependency]);
    let moved = unit_after("dep", edited, &[]);

    let incremental = recompile_after("lib", DEPENDENT, &baseline, &[&moved], &[true]);
    let whole = unit_after("lib", DEPENDENT, &[&moved]);

    (baseline, incremental, whole)
}

/// A read of another unit stands where the part read is the part that was read, whatever else of the unit moved. `/dep`'s `double` is respelled under its signature, so `twice`, which read the signature, is reused; `two`, which unfolded the body, is elaborated again; and `bound` and `unrelated`, which read nothing that moved, are reused. The unit is the one a whole compile after the edited `/dep` stores, what each stage recorded of `/dep` with it.
#[test]
fn a_dependency_respelled_under_its_signature_redoes_what_unfolded_it_and_no_other() {
    let (baseline, incremental, whole) =
        after_an_edited_dependency(&DEPENDENCY.replace("n + n", "n + n + 0"));

    assert!(
        reuses_body(&baseline, &incremental, "twice"),
        "a declaration that read a signature that stands was elaborated again"
    );
    assert!(
        !reuses_body(&baseline, &incremental, "two"),
        "a declaration that unfolded a body that moved was reused"
    );
    assert!(reuses_body(&baseline, &incremental, "bound"));
    assert!(reuses_body(&baseline, &incremental, "unrelated"));
    assert_declarations_agree(whole.core(), incremental.core());
    assert_stored_alike(&whole, &incremental);
}

/// A signature of another unit that moved reaches what read it: `double`'s parameter is renamed, a binder's name being in what a dependent is handed, so `twice` and `two` are elaborated again, and `bound`, which read `limit` alone, is reused.
#[test]
fn a_dependency_whose_signature_moved_redoes_what_read_it() {
    let (baseline, incremental, whole) = after_an_edited_dependency(&DEPENDENCY.replace(
        "double(n: Nat) -> Nat => n + n",
        "double(m: Nat) -> Nat => m + m",
    ));

    assert!(
        !reuses_body(&baseline, &incremental, "twice"),
        "a declaration that read a signature that moved was reused"
    );
    assert!(!reuses_body(&baseline, &incremental, "two"));
    assert!(reuses_body(&baseline, &incremental, "bound"));
    assert!(reuses_body(&baseline, &incremental, "unrelated"));
    assert_declarations_agree(whole.core(), incremental.core());
    assert_stored_alike(&whole, &incremental);
}

/// A unit that moved in nothing its dependent read moves nothing of the dependent: `/dep` gains a declaration, and every declaration of `/lib` is reused.
#[test]
fn a_dependency_that_gained_a_declaration_redoes_nothing_of_its_dependent() {
    let (baseline, incremental, whole) =
        after_an_edited_dependency(&format!("{DEPENDENCY}\npub def spare: Nat = 9;\n"));

    for name in ["twice", "two", "bound", "unrelated"] {
        assert!(
            reuses_body(&baseline, &incremental, name),
            "{name} was elaborated again"
        );
    }
    assert_declarations_agree(whole.core(), incremental.core());
    assert_stored_alike(&whole, &incremental);
}

/// What a unit records of another unit's parts follows what its declarations read now: `bound` stops reading `/dep`'s `limit`, which nothing else read, and `unrelated` starts reading `double`'s body, which `two` read already, so the record of `limit` is taken out and the one of `double` stands, as a whole compile of the edited text records them.
#[test]
fn what_a_unit_records_of_another_follows_what_its_declarations_read_now() {
    let dependency = unit_after("dep", DEPENDENCY, &[]);
    let baseline = unit_after("lib", DEPENDENT, &[&dependency]);
    let edited = DEPENDENT
        .replace("pub def bound: Nat = limit;", "pub def bound: Nat = 4;")
        .replace(
            "pub def unrelated: Nat = 7;",
            "pub def unrelated: Eq()(double(2), 4) = Eq/refl();",
        );

    let incremental = recompile_after("lib", &edited, &baseline, &[&dependency], &[false]);

    assert!(reuses_body(&baseline, &incremental, "twice"));
    assert_stored_alike(&unit_after("lib", &edited, &[&dependency]), &incremental);
}

/// What [`UNTAKEN`] holds of another unit: `f` names `/dep`'s `spin` in the arm no reduction takes, and `spin` is made total in `/dep`.
#[test]
fn a_definition_partial_only_through_another_units_name_in_an_untaken_arm_turns_total_with_it() {
    let dependency = "use /std/{Nat}\n\npub def spin(n: Nat) -> Nat => spin(n);\n";
    let dependent = "use /std/{Nat}
use /dep/{spin}

pub def f: Nat =
    match true
    | true => 1
    | false => spin(0)
    end;
";
    let before = unit_after("dep", dependency, &[]);
    let baseline = unit_after("lib", dependent, &[&before]);
    let moved = unit_after("dep", &dependency.replace("=> spin(n);", "=> n;"), &[]);

    let incremental = recompile_after("lib", dependent, &baseline, &[&moved], &[true]);

    assert_stored_alike(&unit_after("lib", dependent, &[&moved]), &incremental);
}

/// An arm knows its case of a recursion another unit holds, by the verdict that unit published: `row` is accepted by its guard on `/dep`'s `count` while nothing unfolds it, and by what the call computes to once `/dep` makes it end.
#[test]
fn a_guard_on_another_units_recursion_is_judged_again_once_it_ends() {
    let dependency = "use /std/{Nat}\n\npub def count(n: Nat) -> Nat => match n | 0 => 3 | k + 1 => count(k + 1) end;\n";
    let dependent = "use /std/{Nat}
use /std/Bool/{Holds}
use /dep/{count}

pub def need(n: Nat, @_: Holds(n < 9)) -> Nat => n;
pub def row: Nat = match count(5) < 9 | true => need(count(5)) | false => 0 end;
";
    let before = unit_after("dep", dependency, &[]);
    let baseline = unit_after("lib", dependent, &[&before]);
    let moved = unit_after("dep", &dependency.replace("count(k + 1)", "count(k)"), &[]);

    let incremental = recompile_after("lib", dependent, &baseline, &[&moved], &[true]);

    assert_stored_alike(&unit_after("lib", dependent, &[&moved]), &incremental);
}

/// `/dep` holds `Wrap`, whose parameter is as positive as `Arrow`, which it holds, takes its own.
const ARROW: &str = "pub induct Arrow(T: Type): pub Type
| arrow(t: T)
end

pub induct Wrap(T: Type): pub Type
| wrap(a: Arrow(T))
end
";

/// `/lib` ties `Knot` through `/dep`'s `Wrap`.
const KNOT: &str = "use /dep/{Wrap}

pub induct Knot: pub Type
| knot(w: Wrap(Knot))
end
";

/// `declarations`, elaborated already, put to the certifier alone with the prelude and then `units` in scope.
fn certified_after(declarations: &Declarations, units: &[&Unit]) -> Vec<curios_cert::Refusal> {
    with_prelude(|prelude| {
        let scope = prelude.iter().chain(units).copied().collect::<Vec<_>>();

        let globals = crate::globals(Predecessors::over(&scope));

        curios_unit::certify_declarations(
            declarations,
            DEFAULT_BUDGET,
            None,
            &globals,
            None,
            curios_unit::Alongside::default(),
        )
        .0
        .into_refusals()
    })
}

/// A family whose parameter turns negative only through a family it holds is composed through at the vector a whole compile files: `Arrow` respelled to take `T` to a function's domain leaves `Wrap`'s terms the baseline's, and `Knot`, tied through `Wrap` and admitted while `Arrow` held `T` as a payload, is refused by a certifier reading the recompiled `/dep`.
#[test]
fn a_family_turned_negative_through_one_it_holds_is_composed_through_as_a_whole_compile_files_it() {
    let negative = ARROW.replace("| arrow(t: T)", "| arrow(f: (T) -> /std/Nat)");
    let baseline = unit_after("dep", ARROW, &[]);
    let recompiled = recompile_after("dep", &negative, &baseline, &[], &[]);
    let knot = unit_after("lib", KNOT, &[&baseline]);

    assert_eq!(certified_after(knot.core(), &[&baseline]), []);
    let verdicts = certified_after(knot.core(), &[&recompiled]);
    assert!(
        matches!(
            verdicts.as_slice(),
            [verdict] if matches!(verdict.error, curios_cert::Error::NotPositive { .. })
        ),
        "a family tied through a recompiled one that turned negative was admitted: {verdicts:?}"
    );
    assert_stored_alike(&unit_after("dep", &negative, &[]), &recompiled);
}

/// A value computed where its unit is erased ran the erased forms of what it reaches in other units too, each recorded by the digest it had. `/dep`'s `double` is given another body under its signature, so `/lib`'s `twice` is elaborated once and what it erased to is computed again over the `double` that is there now: the unit is the one a whole compile after the edited `/dep` stores.
#[test]
fn a_dependency_given_another_body_reaches_the_value_computed_over_it() {
    let dependency = "use /std/{Nat}\n\npub def double(n: Nat) -> Nat => n + n;\n";
    let dependent = "use /std/{Nat}\nuse /dep/{double}\n\npub def twice: Nat = double(2);\n";
    let before = unit_after("dep", dependency, &[]);
    let baseline = unit_after("lib", dependent, &[&before]);
    let moved = unit_after("dep", &dependency.replace("n + n", "n + n + 1"), &[]);

    let incremental = recompile_after("lib", dependent, &baseline, &[&moved], &[true]);

    assert!(
        reuses_body(&baseline, &incremental, "twice"),
        "a declaration that read a signature that stands was elaborated again"
    );
    assert_stored_alike(&unit_after("lib", dependent, &[&moved]), &incremental);
}

/// A unit `/dep` of two names for a type, which `/lib`'s witnesses are keyed through.
const TYPE_NAMES: &str = "use /std/{Nat, Int, Bool}

pub def First: Type = Nat;

pub def Second: Type = Int;
";

/// A unit `/lib` of a witness at each of `/dep`'s two names, and a declaration that asks each.
const KEYED: &str = "use /std/{Str}
use /dep/{First, Second}

pub concept Named(A: Type): pub Type {
    name(A) -> Str,
}

satisfy Named(First) {
    name(_) => \"first\",
}

satisfy Named(Second) {
    name(_) => \"second\",
}

pub def first(x: First) -> Str => Named/name(x);

pub def second(x: Second) -> Str => Named/name(x);
";

/// A witness's name holds the key its signature is spelled at, which is read through the definitions the signature names, so one keyed through another unit's name is named by what that name stands for now: `First` stands for another type, and the two names exchange theirs, so that each witness takes the name the other held. No lookup of `/lib` moved. The control gains `/dep` a declaration nothing reads, and every declaration of `/lib` is reused.
#[test]
fn a_witness_keyed_through_a_dependencys_name_is_named_by_what_it_stands_for_now() {
    let dependency = unit_after("dep", TYPE_NAMES, &[]);
    let baseline = unit_after("lib", KEYED, &[&dependency]);
    let after = |edited: &str| {
        let moved = unit_after("dep", edited, &[]);
        let incremental = recompile_after("lib", KEYED, &baseline, &[&moved], &[true]);
        let whole = unit_after("lib", KEYED, &[&moved]);

        assert_declarations_agree(whole.core(), incremental.core());
        assert_stored_alike(&whole, &incremental);

        incremental
    };

    after(&TYPE_NAMES.replace("First: Type = Nat", "First: Type = Bool"));
    after(
        &TYPE_NAMES
            .replace("First: Type = Nat", "First: Type = Int")
            .replace("Second: Type = Int", "Second: Type = Nat"),
    );

    let unmoved = after(&format!("{TYPE_NAMES}\npub def spare: Nat = 9;\n"));
    for name in ["first", "second"] {
        assert!(
            reuses_body(&baseline, &unmoved, name),
            "{name} was elaborated again"
        );
    }
}

/// The same edits to names of the unit's own, whose declarations are lowered again: the witnesses keyed through them are named by what they stand for now.
#[test]
fn a_witness_keyed_through_a_name_of_its_own_unit_is_named_by_what_it_stands_for_now() {
    let library = |first: &str, second: &str| {
        KEYED.replace(
            "use /dep/{First, Second}\n",
            &format!(
                "use /std/{{Nat, Int, Bool}}\n\npub def First: Type = {first};\n\npub def Second: Type = {second};\n"
            ),
        )
    };
    let baseline = unit_after("lib", &library("Nat", "Int"), &[]);

    for (first, second) in [("Bool", "Int"), ("Int", "Nat")] {
        let edited = library(first, second);
        let incremental = recompile_over(&edited, &baseline).expect("the unit compiles");
        let whole = unit_after("lib", &edited, &[]);

        assert_declarations_agree(whole.core(), incremental.core());
        assert_stored_alike(&whole, &incremental);
    }
}
