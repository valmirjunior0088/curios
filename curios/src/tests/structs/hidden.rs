//! A structure's hidden field: declared under `@`, left out where the value is built and where it is read, and a fact wherever the value is in scope.

use {crate::test_support::*, curios_common::fill};

// An invariant written once, on the data it constrains. The literal writes the plain field and the bound is discharged as a call's would be; a function over the value has the bound as a fact, with nothing passed or matched to get it.
#[test]
fn a_hidden_field_is_filled_where_the_value_is_built_and_a_fact_where_it_is_read() {
    let source = r#"
        use /std/{Nat, Str, print};
        use /std/Bool/{Holds};
        struct Positive: pub Type { n: Nat, @positive: Holds(0 < n) }
        let halve(n: Nat, @_: Holds(0 < n)) -> Nat => n / 2;
        let below(p: Positive) -> Nat => halve(p.n);
        print(Nat/to_str(below(Positive { n = 4 })))
        "#;

    assert_eq!(run(source), b"2");
}

// A hidden field that is a value is inferred from the fields that mention it, and may be written: under its label, alone in its run, or its place held.
#[test]
fn a_hidden_field_is_inferred_or_written_under_its_mark() {
    let source = r#"
        use /std/{Nat, Str, print};
        induct Vec(T: Type): (n: Nat) -> pub Type
        | nil(): (0)
        | cons(@n: Nat, head: T, tail: Vec(T)(n)): (n + 1)
        end
        struct Sized: pub Type { @len: Nat, items: Vec(Nat)(len) }
        let two: Vec(Nat)(2) = Vec/cons(7, Vec/cons(8, Vec/nil()));
        let a: Sized = Sized { items = two };
        let b: Sized = Sized { @len = 2, items = two };
        let c: Sized = Sized { @2, two };
        let d: Sized = Sized { @_, items = two };
        print(Nat/to_str(a.len + b.len + c.len + d.len))
        "#;

    assert_eq!(run(source), b"8");
}

// A hidden field takes no position where the value is read: `.0` and a pattern's positional field are the first plain field, and a pattern writes the hidden one under its mark, by its label or alone, as the literal does.
#[test]
fn a_hidden_field_takes_no_position_where_the_value_is_read() {
    let source = r#"
        use /std/{Nat, Str, print};
        induct Vec(T: Type): (n: Nat) -> pub Type
        | nil(): (0)
        | cons(@n: Nat, head: T, tail: Vec(T)(n)): (n + 1)
        end
        struct Sized: pub Type { @len: Nat, items: Vec(Nat)(len) }
        let count(@n: Nat, v: Vec(Nat)(n)) -> Nat => n;
        let read(s: Sized) -> Nat =>
            let Sized { items } = s;
            let Sized { @len = n, items = again } = s;
            let Sized { @m, _ } = s;
            count(items) + count(s.0) + count(again) + n + m;
        print(Nat/to_str(read(Sized { items = Vec/cons(7, Vec/cons(8, Vec/nil())) })))
        "#;

    assert_eq!(run(source), b"10");
}

// A pattern writes a hidden field under its mark wherever it stands — a `let`, a lambda's parameter, an arm — and one a pattern writes alone is bound by its place in its run, a fact under the name the pattern gives it.
#[test]
fn a_pattern_writes_a_hidden_field_under_its_mark() {
    let source = r#"
        use /std/{Nat, Str, print};
        use /std/Bool/{Holds};
        struct Positive: pub Type { n: Nat, @positive: Holds(0 < n) }
        struct Sized: pub Type { @len: Nat, items: Nat }
        let halve(n: Nat, @_: Holds(0 < n)) -> Nat => n / 2;
        let proved(p: Positive) -> Nat => let Positive { n, @ok } = p; halve(n, @ok);
        let lambda: (Sized) -> Nat = (Sized { @len = l, items }) => l + items;
        let arm(s: Sized) -> Nat => match s | Sized { @l, items } => l * items end;
        print(Nat/to_str(proved(Positive { n = 8 }) * 100 + lambda(Sized { @len = 2, items = 3 }) * 10 + arm(Sized { @len = 2, items = 3 })))
        "#;

    assert_eq!(run(source), b"456");
}

// What `pattern`, written over a `Sized`, is refused with.
fn refused_pattern(pattern: &str) -> String {
    error(&fill!(
        "use /std/{Nat, Str, print};
        struct Sized: pub Type { @len: Nat, items: Nat }
        let read(s: Sized) -> Nat => let ${pattern} = s; 0;
        print(Nat/to_str(read(Sized { items = 1 })))",
        pattern,
    ))
}

// A pattern holds a hidden field to its mark as the literal does: its label written with no mark is that field unmarked.
#[test]
fn a_patterns_hidden_field_written_bare_is_refused_as_unmarked() {
    let unmarked = refused_pattern("Sized { len = n, items }");

    assert!(unmarked.contains("unmarked field"), "{unmarked}");
    assert!(unmarked.contains("write it `@len = ...`"), "{unmarked}");
}

// A pattern reads its fields in their declared order, each past the one before it.
#[test]
fn a_patterns_field_written_out_of_order_is_refused() {
    let reordered = refused_pattern("Sized { items, @len = n }");

    assert!(reordered.contains("field out of order"), "{reordered}");
}

// A hidden field written alone is placed by its run, ahead of the plain field the run precedes, as a literal's is.
#[test]
fn a_patterns_hidden_field_past_its_run_has_no_slot() {
    let late = refused_pattern("Sized { items, @n }");

    assert!(late.contains("this `@` member has no slot"), "{late}");
}

// A bound nothing fills is refused where the value is built, as a field of its structure and by the proposition it states.
#[test]
fn a_hidden_field_nothing_fills_is_refused_at_the_literal() {
    let source = r#"
        use /std/{Nat, Str, print};
        use /std/Bool/{Holds};
        struct Positive: pub Type { n: Nat, @positive: Holds(0 < n) }
        let first(m: Nat) -> Nat => Positive { n = m }.n;
        print(Nat/to_str(first(1)))
        "#;

    let report = error(source);
    assert!(
        report.contains(
            "undischarged bound\n│  the bound `positive` of `Positive` was not discharged"
        ),
        "{report}"
    );
    assert!(
        report.contains("nothing discharged `Holds(0 < m)`"),
        "{report}"
    );
    assert!(report.contains("{ @... }"), "{report}");
}

// A plain entry never fills a hidden field, a hidden entry is written ahead of the plain field it precedes, and its name is held to the field it fills.
#[test]
fn a_hidden_fields_entry_is_held_to_its_mark_its_run_and_its_name() {
    let prelude = r#"
        use /std/{Nat, Str, print};
        induct Vec(T: Type): (n: Nat) -> pub Type
        | nil(): (0)
        | cons(@n: Nat, head: T, tail: Vec(T)(n)): (n + 1)
        end
        struct Sized: pub Type { @len: Nat, items: Vec(Nat)(len) }
        let two: Vec(Nat)(2) = Vec/cons(7, Vec/cons(8, Vec/nil()));
        "#;
    let refused = |literal: &str| error(&format!("{prelude}\nprint(Nat/to_str({literal}.len))"));

    let plain = refused("Sized { 2, two }");
    assert!(plain.contains("has 1 field\n│  written: 2"), "{plain}");

    let late = refused("Sized { two, @2 }");
    assert!(late.contains("this `@` member has no slot"), "{late}");

    let misnamed = refused("Sized { @size = 2, items = two }");
    assert!(
        misnamed
            .contains("has no field `@size` at that position\n│  fields in order: `@len`, `items`"),
        "{misnamed}"
    );
}

// A spread copies the plain fields and never the hidden one, which is stated of the fields the new value has: left out it is discharged anew, at the override or at the base's own field, and the author who means the base's proof writes it.
#[test]
fn a_spread_fills_a_hidden_field_anew() {
    let source = r#"
        use /std/{Nat, Str, print};
        use /std/Bool/{Holds};
        struct Positive: pub Type { n: Nat, @ok: Holds(0 < n) }
        let p: Positive = Positive { n = 4 };
        let q: Positive = Positive { ..p, n = 9 };
        let keep(p: Positive) -> Positive => Positive { ..p };
        let same(p: Positive) -> Positive => Positive { ..p, @ok = p.ok };
        print(Nat/to_str(q.n + keep(p).n + same(p).n))
        "#;

    assert_eq!(run(source), b"17");
}

// A spread whose override breaks the bound is refused as the literal written out would be: the base's proof is of the base's field, and is never carried over.
#[test]
fn a_spread_does_not_carry_a_bound_its_override_breaks() {
    let source = r#"
        use /std/{Nat, Str, print};
        use /std/Bool/{Holds};
        struct Positive: pub Type { n: Nat, @ok: Holds(0 < n) }
        let p: Positive = Positive { n = 4 };
        print(Nat/to_str(Positive { ..p, n = 0 }.n))
        "#;

    let report = error(source);
    assert!(
        report.contains("the bound `ok` of `Positive` was not discharged"),
        "{report}"
    );
}

// A hidden field takes no part in a derived witness: `Spell` writes the literal its author writes, and the text read back infers the field again.
#[test]
fn a_derived_spelling_leaves_a_hidden_field_out() {
    let source = r#"
        use /std/{Nat, Str, Spell, print};
        use /std/Bool/{Holds};
        struct Positive: pub Type { n: Nat, @ok: Holds(0 < n) }
        satisfy Spell(Positive) { .. }
        print(Spell/spell(Positive { n = 4 }))
        "#;

    assert_eq!(run(source), b"Positive { n = 4 }");
}

// A hidden field between two plain ones moves neither: where the value is built the bound over the first is discharged, and where it is read `.0`, `.1` and a pattern's two positional fields are the plain fields on either side of it.
#[test]
fn a_hidden_field_between_two_plain_ones_moves_neither_position() {
    let source = r#"
        use /std/{Nat, Str, print};
        use /std/Bool/{Holds};
        struct Mid: pub Type { a: Nat, @ok: Holds(0 < a), b: Nat }
        let m: Mid = Mid { a = 1, b = 20 };
        let Mid { first, second } = m;
        print(Nat/to_str((m.0 + first) * 100 + m.1 + second))
        "#;

    assert_eq!(run(source), b"240");
}
