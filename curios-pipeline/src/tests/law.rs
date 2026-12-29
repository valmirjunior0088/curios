//! Which laws a search applies by itself: what one states, who sees it and where it stands, over units compiled one after another, and what a compile over a baseline asks again of them.

use {super::test_support::*, curios_common::fill, curios_unit::Unit};

/// A library that builds a list by a recursion and states `law` of its length.
fn library(law: &str) -> Unit {
    unit_of(&fill!(
        r#"
        use /std/{Nat, List, Eq, prove}
        use /std/Bool/{Holds}

        pub def build(n: Nat) -> List(Nat) => match n | 0 => [] | k + 1 => [k, ..build(k)] end;

        def length(n: Nat) -> Eq()(List/length(build(n)), n) =>
            match n | 0 => Eq/refl() | k + 1 => Eq/cong((m: Nat) => m + 1, length(k)) end;

        ${law}
        "#,
        law
    ))
}

/// What a program that claims `claimed` of a number `n`, over `units`, is told.
fn claiming(claimed: &str, units: &[&Unit]) -> Result<(), String> {
    claiming_of("n: Nat", claimed, units)
}

/// What a program that claims `claimed` of `binders`, over `units`, is told.
fn claiming_of(binders: &str, claimed: &str, units: &[&Unit]) -> Result<(), String> {
    let program = fill!(
        r#"
        use /std/{Nat, List, prove}
        use /std/Bool/{Holds}

        def f(${binders}) -> Holds(${claimed}) => prove();

        /std/print("")
        "#,
        binders,
        claimed
    );

    checked_after(&program, units)
        .verdict
        .map(|_| ())
        .map_err(String::from)
}

/// A law is applied to another unit's function by what it states and by its being public, whichever of the two ways an equation is written, and what does not follow from it is refused.
#[test]
fn a_public_law_a_dependency_states_of_its_function_is_applied() {
    for law in [
        "pub def built(n: Nat) -> Eq()(List/length(build(n)), n) => length(n);",
        "pub def built(n: Nat) -> Holds(List/length(build(n)) == n) => let _ = length(n); prove();",
    ] {
        let library = library(law);
        claiming("List/length(/lib/build(n)) <= n", &[&library])
            .unwrap_or_else(|refusal| panic!("`{law}`: {refusal}"));
        let refusal = claiming("List/length(/lib/build(n)) < n", &[&library])
            .expect_err("a list is not shorter than it is");
        assert!(refusal.contains("undischarged bound"), "{refusal}");
    }
}

/// A law may say that its two calls come to a number a definition holds, and one witness may be handed to both, as one type is: neither makes it a law of some calls only.
#[test]
fn a_law_may_name_a_number_and_hand_one_witness_to_both_calls() {
    for (declared, holds, fails) in [
        (
            r#"
            pub def width: Nat = 3;

            pub def row(n: Nat) -> List(Nat) => match n | 0 => [0, 0, 0] | k + 1 => row(k) end;

            pub def wide(n: Nat) -> Eq()(List/length(row(n)), width) =>
                match n | 0 => Eq/refl() | k + 1 => wide(k) end;
            "#,
            "List/length(/lib/row(n)) <= 3",
            "List/length(/lib/row(n)) <= 2",
        ),
        (
            r#"
            pub def many(@T: Type, use /std/ops/Eql(T), xs: List(T)) -> Nat =>
                match xs | [] => 0 | [_, ..rest] => many(rest) + 1 end;

            pub def kept(@T: Type, use /std/ops/Eql(T), xs: List(T)) -> List(T) =>
                match xs | [] => [] | [x, ..rest] => [x, ..kept(rest)] end;

            pub def as_many(@T: Type, use /std/ops/Eql(T), xs: List(T)) -> Eq()(many(kept(xs)), many(xs)) =>
                match xs
                | [] => Eq/refl()
                | [_, ..rest] => Eq/cong((m: Nat) => m + 1, as_many(rest))
                end;
            "#,
            "/lib/many(/lib/kept(/lib/build(n))) <= /lib/many(/lib/build(n))",
            "/lib/many(/lib/kept(/lib/build(n))) < /lib/many(/lib/build(n))",
        ),
    ] {
        let library = library(declared);
        claiming(holds, &[&library]).unwrap_or_else(|refusal| panic!("`{holds}`: {refusal}"));
        let refusal = claiming(fails, &[&library]).expect_err("the law says no more");
        assert!(refusal.contains("undischarged bound"), "{refusal}");
    }
}

/// What a call hides may be a number, as the length of a list is where its type holds it. A law may say that number, which is then looked into as what the bound shows is; two calls that hide two numbers are two unknowns; and one a call hides and the other shows is one parameter of the law.
#[test]
fn a_number_a_call_hides_is_read_as_one_it_shows() {
    let library = library(
        r#"
        def copied(xs: List(Nat)) -> List(Nat) => match xs | [] => [] | [x, ..rest] => [x, ..copied(rest)] end;

        def as_long(xs: List(Nat)) -> Eq()(List/length(copied(xs)), List/length(xs)) =>
            match xs | [] => Eq/refl() | [_, ..rest] => Eq/cong((m: Nat) => m + 1, as_long(rest)) end;

        pub def items(@m: Nat, v: List/Sized(Nat, m)) -> List(Nat) => copied(v.list);

        pub def every_item(@m: Nat, v: List/Sized(Nat, m)) -> Holds(List/length(items(v)) == m) =>
            let _ = as_long(v.list);
            prove();

        pub def filled(@m: Nat, x: Nat) -> List(Nat) => match m | 0 => [] | k + 1 => [x, ..filled(@k, x)] end;

        pub def as_wide(@m: Nat, x: Nat) -> Eq()(List/length(filled(@m, x)), m) =>
            match m | 0 => Eq/refl() | k + 1 => Eq/cong((n: Nat) => n + 1, as_wide(@k, x)) end;

        def many(xs: List(Nat)) -> Nat => match xs | [] => 0 | [_, ..rest] => many(rest) + 1 end;

        def as_many(xs: List(Nat)) -> Eq()(many(xs), List/length(xs)) =>
            match xs | [] => Eq/refl() | [_, ..rest] => Eq/cong((m: Nat) => m + 1, as_many(rest)) end;

        pub def counted(@m: Nat, v: List/Sized(Nat, m)) -> Nat => many(v.list);

        pub def same(m: Nat, x: Nat) -> List/Sized(Nat, m) => List/Sized/replicate(m, x);

        pub def of_same(m: Nat, x: Nat) -> Holds(counted(same(m, x)) == m) =>
            let _ = as_many(List/replicate(m, x));
            let _ = List/replicate/length(m, x);
            prove();
        "#,
    );

    for (binders, holds, fails) in [
        (
            "a: List(Nat), b: List(Nat), v: List/Sized(Nat, List/length([..a, ..b]))",
            "List/length(/lib/items(v)) <= List/length(a) + List/length(b)",
            "List/length(/lib/items(v)) < List/length(a) + List/length(b)",
        ),
        (
            "n: Nat",
            "List/length(/lib/filled(@n, 0)) + List/length(/lib/filled(@(n + n), 0)) <= 3 * n",
            "List/length(/lib/filled(@n, 0)) + List/length(/lib/filled(@(n + n), 0)) < 3 * n",
        ),
        (
            "n: Nat",
            "/lib/counted(/lib/same(n, 0)) <= n",
            "/lib/counted(/lib/same(n, 0)) < n",
        ),
    ] {
        claiming_of(binders, holds, &[&library])
            .unwrap_or_else(|refusal| panic!("`{holds}`: {refusal}"));
        let refusal = claiming_of(binders, fails, &[&library]).expect_err("the laws say no more");
        assert!(refusal.contains("undischarged bound"), "{refusal}");
    }
}

/// A law may leave a call of the very values it was asked of, with a proof it writes for it: the call is looked up once whatever proof it holds, so the search ends, and says that the bound is refused and not that it ran out.
#[test]
fn a_law_that_leaves_the_call_it_was_asked_of_is_asked_once() {
    let library = library(
        r#"
        pub def twice(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => twice(k) + 2 end;

        pub def mix(s: Nat, t: Nat, @e: Holds(t <= t)) -> Nat =>
            match s | 0 => t | k + 1 => mix(k, t, @e) end;

        pub def again(t: Nat, e: Holds(t <= t)) -> Holds(t <= t) => e;

        def answers(s: Nat, t: Nat, @e: Holds(t <= t)) -> Eq()(mix(s, t, @e), t) =>
            match s | 0 => Eq/refl() | k + 1 => answers(k, t, @e) end;

        pub def settled(
            s: Nat,
            t: Nat,
            @e: Holds(t <= t),
        ) -> Eq()(mix(twice(s), t, @e), mix(t, t, @again(t, e))) =>
            Eq/trans(answers(twice(s), t, @e), Eq/sym(answers(t, t, @again(t, e))));
        "#,
    );
    let refusal = claiming("/lib/mix(/lib/twice(n), /lib/twice(n)) <= 3", &[&library])
        .expect_err("twice a number may be more than three");

    assert!(refusal.contains("undischarged bound"), "{refusal}");
    assert!(!refusal.contains("ran out"), "{refusal}");
}

/// What is no law the search applies: one nobody outside its unit sees, one with a premise the calls do not fix, one of some calls only, one written the other way round, and an inequality. The refusal says which call the search applied none to.
#[test]
fn a_statement_that_is_no_law_of_two_calls_is_left_to_a_line_that_names_it() {
    for law in [
        "def built(n: Nat) -> Eq()(List/length(build(n)), n) => length(n);",
        "pub def built(n: Nat, h: Holds(0 < n)) -> Eq()(List/length(build(n)), n) => length(n);",
        "pub def built(n: Nat) -> Eq()(List/length(build(n + n)), n + n) => length(n + n);",
        "pub def built(n: Nat) -> Eq()(n, List/length(build(n))) => Eq/sym(length(n));",
        "pub def built(n: Nat) -> Holds(List/length(build(n)) <= n) => let _ = length(n); prove();",
    ] {
        let refusal = claiming("List/length(/lib/build(n)) <= n", &[&library(law)])
            .expect_err("no law the search applies says so");
        assert!(
            refusal.contains("the search applies no law to `List/length("),
            "`{law}`: {refusal}"
        );
    }
}

/// A law stands with its function: one a third package states of it is read by nobody, so no package decides what another's function is known to come to.
#[test]
fn a_law_that_stands_apart_from_its_function_is_not_applied() {
    let library = library("pub def told(n: Nat) -> Nat => n;");
    let apart = unit_after(
        "apart",
        r#"
        use /std/{Nat, List, Eq}

        pub def built(n: Nat) -> Eq()(List/length(/lib/build(n)), n) =>
            match n | 0 => Eq/refl() | k + 1 => Eq/cong((m: Nat) => m + 1, built(k)) end;
        "#,
        &[&library],
    );
    let refusal = claiming("List/length(/lib/build(n)) <= n", &[&library, &apart])
        .expect_err("no law stands with the function");

    assert!(
        refusal.contains("the search applies no law to `List/length("),
        "{refusal}"
    );
}

/// A declaration kept over a baseline asked which laws a dependency states of its function, and is made again where that moved, a law gained as well as one lost: what a compile over a baseline stores is what a whole one does.
#[test]
fn a_law_a_dependency_gains_or_loses_is_asked_for_again() {
    let shapes = |law: &str| {
        unit_of(&fill!(
            r#"
            use /std/{Nat, Eq}

            pub induct Shape: pub Type | dot() | square(side: Nat) end

            pub def area(s: Shape) -> Nat => match s | dot() => 0 | square(n) => n end;
            pub def twice(s: Shape) -> Shape =>
                match s | dot() => Shape/dot() | square(n) => Shape/square(n + n) end;

            ${law}
            "#,
            law
        ))
    };
    let stated = shapes(
        "pub def doubled(s: Shape) -> Eq()(area(twice(s)), area(s) + area(s)) => match s | dot() => Eq/refl() | square(_) => Eq/refl() end;",
    );
    let unstated = shapes("");
    // Proved by the law where there is one, and by the shape's cases where there is none.
    let user = r#"
        use /std/{prove}
        use /std/Bool/{Holds}
        use /lib/{Shape}

        pub def within(s: Shape, h: Holds(/lib/area(s) <= 4)) -> Holds(/lib/area(/lib/twice(s)) <= 8) =>
            prove();
    "#;

    for (before, after) in [(&unstated, &stated), (&stated, &unstated)] {
        let baseline = unit_after("user", user, &[before]);
        let whole = unit_after("user", user, &[after]);
        let incremental = recompile_after("user", user, &baseline, &[after], &[true]);

        assert_declarations_agree(whole.core(), incremental.core());
        assert_stored_alike(&whole, &incremental);
    }
}
