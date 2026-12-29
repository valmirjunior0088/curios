//! What a declaration costs is its own: a unit accepts it at every budget it is accepted at alone, and what a scope costs to bring in is spent on no declaration's.
//!
//! Each case finds the smallest budget one declaration is accepted under and puts many to it, so nothing here states a figure the library's growth would move.

use {
    super::test_support::*,
    crate::{compile::test_support::*, *},
    curios_cert::Rechecked,
    curios_common::fill,
    curios_core::Places,
    curios_erase::{Erasures, certified_units, erase_program},
    curios_lower::UnitSource,
    curios_prelude::with_prelude,
    curios_surface::{RootSource, SYNTAX},
    curios_unit::{Predecessors, Unit},
    std::fmt::Write,
};

/// The smallest budget `accepted` takes, to within a sixteenth: doubled until it is taken, then halved in four times between the last refused and the first taken.
fn smallest(accepted: impl Fn(u64) -> bool) -> u64 {
    let mut taken = 1_024;
    while !accepted(taken) {
        taken *= 2;
        assert!(taken < 1 << 32, "accepted under no budget");
    }
    let mut refused = taken / 2;
    for _ in 0..4 {
        let middle = refused + (taken - refused) / 2;
        match accepted(middle) {
            true => taken = middle,
            false => refused = middle,
        }
    }

    taken
}

/// Twelve aliases, each applying the one before it twice, so reading through the last costs four thousand unfoldings.
fn aliases() -> String {
    let mut source = String::from("def W1(A: Type) -> Type => A;\n");
    for index in 2..=12 {
        let below = index - 1;
        writeln!(
            source,
            "def W{index}(A: Type) -> Type => W{below}(W{below}(A));"
        )
        .unwrap();
    }

    source
}

/// `count` families that name nothing of one another, each with one payload read through the aliases.
fn families(count: usize) -> String {
    let mut source = aliases();
    for index in 1..=count {
        writeln!(
            source,
            "induct T{index}(A: Type): Type\n| leaf{index}()\n| node{index}(W12(T{index}(A)))\nend"
        )
        .unwrap();
    }
    source.push_str("/std/Io/pure(())\n");

    source
}

/// `count` values that name nothing of one another, each at a type of its own read through the aliases: a family apiece, so every value costs what the others do and no reading of one type answers for another.
fn values(count: usize) -> String {
    let mut source = aliases();
    for index in 1..=count {
        writeln!(
            source,
            "induct B{index}: Type\n| b{index}()\nend\ndef value{index}: W12(B{index}) = B{index}/b{index}();"
        )
        .unwrap();
    }
    source.push_str("/std/Io/pure(())\n");

    source
}

/// One value at a type read through the aliases, in a definition of three parameters each at `sort`, which nothing of what the definition costs reads: at `Sort` it leaves three sorts to its caller, and at `Type` none.
fn value_over(sort: &str) -> String {
    let mut source = aliases();
    writeln!(
        source,
        "induct B: Type\n| b()\nend\ndef value(@S1: {sort}, @S2: {sort}, @S3: {sort}, s1: S1, s2: S2, s3: S3) -> W12(B) => B/b();"
    )
    .unwrap();
    source.push_str("/std/Io/pure(())\n");

    source
}

/// Whether `source` is taken under `budget` over `scope` by everything that judges it: elaborated, certified by the certifier and erased.
fn checks(source: &str, budget: u64, scope: &[&Unit]) -> bool {
    let entrypoint = entrypoint_of(source);

    check_entrypoint(
        &Judging {
            budget,
            ..Judging::default()
        },
        Predecessors::over(scope),
        &SYNTAX,
        &UnitSource::entry(&entrypoint, &RootSource::none()),
        None,
        EntryTail::Program,
        Told {
            observe: &mut |_: Stage<'_>| {},
            read: None,
            elaborated: None,
            progress: &mut |_| {},
        },
    )
    .is_ok_and(|checked| checked.verdict.is_ok())
}

/// Whether `source`, elaborated under the default budget, erases under `budget`.
fn erases(source: &str, budget: u64) -> bool {
    let entrypoint = entrypoint_of(source);

    with_prelude(|prelude| {
        let predecessors = Predecessors::over(prelude);
        let program = elaborate_and_zonk(
            &Judging::default(),
            predecessors,
            &SYNTAX,
            &entrypoint,
            &RootSource::none(),
            EntryTail::Program,
            &mut |_| {},
        )
        .expect("the program elaborates");
        let globals = crate::globals(predecessors);
        let (rechecked, lender) = curios_cert::certify_program(&program, budget, None, &globals);
        let Rechecked::Accepted(program) = rechecked else {
            return false;
        };
        let places = Places::of(&program.as_program().declarations);
        erase_program(
            (&lender, budget),
            Erasures::of(
                &certified_units(&predecessors.filed()),
                &predecessors.erased(),
            ),
            (&program.filed(&places), &program.closed()),
            None,
            SYNTAX,
        )
        .is_ok()
    })
}

/// Sixteen families that name nothing of one another are taken under the budget one of them is: in either checker, what decides a family's vectors, its sizing and its obligations spends that family's budget, not one the unit shares or one its scope's families draw on.
#[test]
fn a_unit_takes_its_families_under_the_budget_one_of_them_takes() {
    with_prelude(|prelude| {
        let one = smallest(|budget| checks(&families(1), budget, prelude));

        assert!(
            checks(&families(16), one, prelude),
            "sixteen independent families are refused under {one}, which one of them is taken under"
        );
    });
}

/// A program is taken under the budget it takes whatever else its scope holds: a unit of families and witnesses it never asks for is brought in on no declaration's budget, and judged by no walk but its own.
#[test]
fn a_program_is_taken_under_the_same_budget_whatever_its_scope_holds() {
    let mut library = String::from("use /std/{Show, Str}\n");
    for index in 1..=128 {
        library.push_str(&fill!(
            "pub induct B${index}: pub Type\n| b${index}()\nend\nsatisfy Show(B${index}) {\n    show(_) => \"b\",\n}\n",
            index
        ));
    }
    let program = "/std/print(\"Hello, Curios!\\n\")\n";

    with_prelude(|prelude| {
        let modules = mounted("lib", &library);
        let library = compile_units(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &[(UnitSource::mounted(&modules), None)],
            None,
            &mut |_| {},
        )
        .map_err(String::from)
        .expect("the library compiles")
        .pop()
        .expect("one unit was compiled");
        let mut wider = prelude.to_vec();
        wider.push(&library);

        let alone = smallest(|budget| checks(program, budget, prelude));

        assert!(
            checks(program, alone, &wider),
            "a program taken under {alone} is refused under it once its scope holds a unit it does not read"
        );
    });
}

/// Sixteen values that name nothing of one another erase under the budget one of them does.
#[test]
fn a_unit_erases_its_values_under_the_budget_one_of_them_takes() {
    let one = smallest(|budget| erases(&values(1), budget));

    assert!(
        erases(&values(16), one),
        "sixteen independent values are refused by erasure under {one}, which one of them erases under"
    );
}

/// A definition that leaves three sorts to its caller is taken under the budget it is taken under leaving none: the certifier judges it once at each of the eight assignments of them, each under the whole budget, so what it costs to accept is what one assignment costs.
#[test]
fn a_definition_leaving_sorts_open_is_taken_under_the_budget_one_assignment_takes() {
    with_prelude(|prelude| {
        let at_type = smallest(|budget| checks(&value_over("Type"), budget, prelude));

        assert!(
            checks(&value_over("Sort"), at_type, prelude),
            "a definition leaving three sorts open is refused under {at_type}, which it is taken under at `Type`"
        );
    });
}

/// What stops the unit of `row` under a mebiunit: `f` holds an arm the certifier refuses and withdraws, beside the row `(false, true)`, which is `row`; `count` counts down to `true`, and `costly` matches on a count no such budget affords.
fn beside_a_withdrawn_arm(row: &str) -> Result<(), String> {
    let modules = mounted(
        "lib",
        &fill!(
            r#"use /std/{Nat, Bool}

pub def F(c: Bool) -> Type => match c | true => (Nat) -> Nat | false => Nat end;
pub def either(b: Bool, e: Bool) -> Bool => match b | true => true | false => e end;
def count(n: Nat) -> Bool => match n | 0 => true | k + 1 => count(k) end;
pub def costly(_n: Nat) -> Nat => match count(10000000) | true => 0 | false => 1 end;
pub def f(b: Bool, e: Bool, d: Bool, x: F(either(b, e))) -> Nat =>
    match (either(b, e), d)
    | (false, true) => ${row}
    | (_, false) => match b | true => x(1) | false => 2 end
    | (true, true) => 3
    end;
"#,
            row
        ),
    );

    with_prelude(|prelude| {
        compile_units(
            &Judging {
                budget: 1 << 20,
                ..Judging::default()
            },
            Predecessors::over(prelude),
            &SYNTAX,
            &[(UnitSource::mounted(&modules), None)],
            None,
            &mut |_| {},
        )
    })
    .map(|_| ())
    .map_err(String::from)
}

/// Erasure asks which arm a match takes only in a declaration whose judgment withdrew an arm. A match on a closed term past a whole budget is refused there, by the term, and compiles in a declaration of its own with nothing computed.
#[test]
fn a_costly_match_is_refused_beside_a_withdrawn_arm_and_compiles_apart_from_one() {
    let refused = beside_a_withdrawn_arm("match count(10000000) | true => 0 | false => 1 end")
        .expect_err("the question outruns its budget");
    assert!(
        refused.contains("erasing:") && refused.contains("count("),
        "{refused}"
    );

    assert_eq!(beside_a_withdrawn_arm("costly(0)"), Ok(()));
}
