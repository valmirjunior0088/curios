//! Derived comparisons: a witness of `Cmp` written of the `Ord` its key resolves, whoever wrote that one, and the group the two are declared as.

use {crate::test_support::*, curios_common::fill};

/// The names these programs use, and a type of two values with its equality.
const TWO: &str = r#"
use /std/{Nat, Bool, Str, Ordering, Eq, print}
use /std/ops/{Cmp, Eql, Ord}
induct Two: pub Type | low() | high() end
satisfy Eql(Two) { .. }
satisfy Eql/Lawful(Two) { .. }
"#;

/// A derived `Cmp` reads the order its key resolves and not the one a derivation would write: beside an `Ord` written to reverse the declaration's, `<`, `<=`, `>` and `>=` are reversed with it, and the two laws of its `Ord/Lawful` that tie them to `ord` close by reduction.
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
        }
        satisfy Ord/Lawful(Two) {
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
    // What each needs of the other is said, from the first written round, in whichever order the two are.
    let of_cmp = "│  `Cmp(Two)` needs `Ord(Two)` for its derived body, which reads `Ord/ord`\n";
    let of_ord = "│  `Ord(Two)` needs `Cmp(Two)` for its `Cmp` superclass\n";
    let turned = error(&program("satisfy Ord(Two) { .. } satisfy Cmp(Two) { .. }"));
    assert!(apart.contains(&format!("{of_cmp}{of_ord}")), "{apart}");
    assert!(turned.contains(&format!("{of_ord}{of_cmp}")), "{turned}");

    // The order is read by the body a derivation wrote, so its lack is told of that body and never as an argument of a call the reader wrote.
    let unordered = error(&program("satisfy Cmp(Two) { .. }"));
    assert!(
        unordered.contains(
            "wanted: `Ord(Two)`\n│  needed by `Cmp` for its derived body, which reads `Ord/ord`"
        ),
        "{unordered}"
    );

    let uncompared = error(&program("satisfy Ord(Two) { .. }"));
    assert!(
        uncompared.contains("wanted: `Cmp(Two)`\n│  needed by `Ord` for its `Cmp` superclass"),
        "{uncompared}"
    );
}
