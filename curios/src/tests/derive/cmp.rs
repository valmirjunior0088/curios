//! Derived comparisons: a witness of `Cmp` written of the `Ord` its key resolves, whoever wrote that one, the group the two are declared as, and the derived `Ord` a `Cmp` that computes otherwise is refused beside.

use {crate::test_support::*, curios_common::fill};

/// The names these programs use, and a type of two values with its equality.
const TWO: &str = r#"
use /std/{Nat, Bool, Str, Ordering, Eq, print};
use /std/ops/{Cmp, Eql, Ord};
induct Two: pub Type | low() | high() end
satisfy Eql(Two) { .. }
satisfy Eql/Lawful(Two) { .. }
"#;

/// A derived `Cmp` reads the order its key resolves and not the one a derivation would write: beside an `Ord` written to reverse the declaration's, `<`, `<=`, `>` and `>=` are reversed with it, and the two laws that tie them to `ord` close by reduction.
#[test]
fn a_derived_comparison_reads_a_written_order() {
    let source = fill!(
        r#"${TWO}
        let reversed(x: Two, y: Two) -> Ordering =>
            match x
            | low() => match y | low() => Ordering/eq() | high() => Ordering/gt() end
            | high() => match y | low() => Ordering/lt() | high() => Ordering/eq() end
            end;
        satisfy Cmp(Two) { .. }
        and Ord(Two) {
            ord = reversed,
            flips(x, y) =>
                match x
                | low() => match y | low() => Eq/refl() | high() => Eq/refl() end
                | high() => match y | low() => Eq/refl() | high() => Eq/refl() end
                end,
            trans(x, y, z, p, q) =>
                match x
                | high() => match z | low() => /std/Bool/True/qed() | high() => /std/Bool/True/qed() end
                | low() =>
                    match z
                    | low() => /std/Bool/True/qed()
                    | high() => match y | low() => match q end | high() => match p end end
                    end
                end,
            eq(x, y, h) =>
                match x
                | low() => match y | low() => Eq/refl() | high() => match h end end
                | high() => match y | low() => match h end | high() => Eq/refl() end
                end,
            is_lt(_, _) => Eq/refl(),
            is_le(_, _) => Eq/refl(),
        }
        let show(b: Bool) -> Str => Str/concat(Bool/to_str(b), " ");
        let _ = print(show(Two/high() < Two/low()))!;
        let _ = print(show(Two/low() <= Two/high()))!;
        let _ = print(show(Two/low() > Two/high()))!;
        print(show(Two/high() >= Two/low()))
        "#,
        TWO
    );

    assert_eq!(run(&source), b"true false true false ");
}

/// A derived `Cmp` reads its key's `Ord`, which holds that `Cmp`, so the two are declared as one group: declared apart each needs the other first, and either alone is refused for the one it lacks.
#[test]
fn a_derived_comparison_and_its_order_are_one_group() {
    let program = |witnesses: &str| {
        fill!(
            r#"${TWO}
            ${witnesses}
            print(Bool/to_str(Two/low() < Two/high()))
            "#,
            TWO,
            witnesses
        )
    };

    assert_eq!(
        run(&program("satisfy Cmp(Two) { .. } and Ord(Two) { .. }")),
        b"true"
    );

    let apart = error(&program("satisfy Cmp(Two) { .. } satisfy Ord(Two) { .. }"));
    assert!(
        apart.contains("the witness of `Cmp(Two)` and the witness of `Ord(Two)` need one another")
            && apart.contains("as one group, `satisfy ... and ...`"),
        "{apart}"
    );

    let unordered = error(&program("satisfy Cmp(Two) { .. }"));
    assert!(unordered.contains("wanted: `Ord(Two)`"), "{unordered}");

    let uncompared = error(&program("satisfy Ord(Two) { .. }"));
    assert!(
        uncompared.contains("wanted: `Cmp(Two)`\n│  needed by `Ord` for its `Cmp` superclass"),
        "{uncompared}"
    );
}

/// The two laws a derived `Ord` ties `<` and `<=` to its order by are proved of what a derived `Cmp` computes. A written one that computes the same is accepted, though it is another function, and one whose `lt` alone or whose `le` alone computes otherwise is refused at the `Ord`, the law it breaks unproved.
#[test]
fn an_order_derives_beside_a_written_comparison_where_it_computes_what_a_derived_one_does() {
    let program = |lt: &str, le: &str| {
        fill!(
            r#"${TWO}
            let rank(x: Two) -> Nat => match x | low() => 0 | high() => 1 end;
            let written(x: Two, y: Two) -> Ordering =>
                Ord/by_tag(
                    rank(x),
                    rank(y),
                    match x
                    | low() => match y | low() => Ordering/eq() | _ => Ordering/eq() end
                    | high() => match y | high() => Ordering/eq() | _ => Ordering/eq() end
                    end,
                );
            satisfy Cmp(Two) {
                lt(x, y) => ${lt},
                le(x, y) => ${le},
            }
            satisfy Ord(Two) { .. }
            print(Bool/to_str(Two/low() < Two/high()))
            "#,
            TWO,
            lt,
            le
        )
    };
    let (lt, le) = (
        "Ordering/is_lt(written(x, y))",
        "Ordering/is_le(written(x, y))",
    );

    assert_eq!(run(&program(lt, le)), b"true");

    for departing in [program("false", le), program(lt, "true")] {
        let report = error(&departing);
        assert!(
            report.contains("type mismatch") && report.contains("satisfy Ord(Two) { .. }"),
            "{report}"
        );
    }
}
