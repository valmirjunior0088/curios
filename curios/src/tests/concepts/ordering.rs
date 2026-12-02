//! The ordering witnesses beyond the numerics: `Ord` and its comparisons on strings, bytes, booleans, lists, options and results, and `Eql`/`Show` on maps.

use {crate::test_support::*, curios_common::fill};

// UTF-8 bytewise order is scalar-value order, so `Ord(Str)` compares code points without decoding: `é` (U+00E9) sorts after `z`, a prefix sorts before its extension, and the empty string before everything.
#[test]
fn strings_compare_by_code_point_and_bytes_and_booleans_bytewise() {
    let source = r#"
        use /std/{Str, Bytes, Bool};
        /std/print(Str/join(",", [
            Bool/to_str("a" < "b"), Bool/to_str("b" < "a"), Bool/to_str("z" < "é"),
            Bool/to_str("ab" < "abc"), Bool/to_str("" <= "a"), Bool/to_str("abc" >= "abd"),
            Bool/to_str(0x[1, 2] < 0x[1, 3]), Bool/to_str(0x[1, 2, 0] > 0x[1, 2]),
            Bool/to_str(false < true), Bool/to_str(true <= false)
        ]))
        "#;

    assert_eq!(
        run(source),
        b"true,false,true,true,true,false,true,true,true,false"
    );
}

// `<`, `<=`, `>` and `>=` ask for `Cmp` alone, so a type compared by one field has the four with no order: two tasks of one rank are neither below the other and each at most the other, which no order says of two different values. `Ord/ord` is refused there for want of the `Ord`.
#[test]
fn a_type_compares_without_an_order() {
    let program = |last: &str| {
        fill!(
            r#"
            use /std/{Nat, Str, Bool, print};
            use /std/ops/{Cmp, Ord};
            struct Task: Type { rank: Nat, id: Nat }
            satisfy Cmp(Task) {
                lt(a, b) => a.rank < b.rank,
                le(a, b) => a.rank <= b.rank,
            }
            let all(a: Task, b: Task) -> Str =>
                Str/join(" ", [
                    Bool/to_str(a < b),
                    Bool/to_str(a <= b),
                    Bool/to_str(a > b),
                    Bool/to_str(a >= b),
                ]);
            let first = Task { rank = 1, id = 9 };
            let tied = Task { rank = 1, id = 0 };
            let second = Task { rank = 2, id = 0 };
            ${last}
            "#,
            last
        )
    };

    assert_eq!(
        run(&program(
            r#"print(Str/join(", ", [all(first, second), all(second, first), all(first, tied)]))"#
        )),
        b"true true false false, false false true true, false true false true"
    );

    let report = error(&program(
        r#"print(match Ord/ord(first, second) | lt() => "lt" | eq() => "eq" | gt() => "gt" end)"#,
    ));
    assert!(report.contains("wanted: `Ord(Task)`"), "{report}");
}

// An order states no law, so a type ordered by one field has one: its `ord` ties two tasks of one rank that are not one, which no total order does, so it has no `Ord/Lawful`. `<` runs and `List/sort_by` sorts by the order, which asks for no law, while `List/sort` is refused for want of the laws, and a map keyed by the type for want of a key.
//
// Mutation-checked: with `List/sort` asking for the order alone, it sorts the tasks.
#[test]
fn an_order_without_laws_compares_and_sorts_by_but_neither_sorts_nor_keys() {
    let program = |last: &str| {
        fill!(
            r#"
            use /std/{Nat, Str, Bool, List, Map, print};
            use /std/ops/{Cmp, Eql, Ord};
            struct Task: Type { rank: Nat, id: Nat }
            satisfy Eql(Task) { .. }
            satisfy Cmp(Task) {
                lt(a, b) => a.rank < b.rank,
                le(a, b) => a.rank <= b.rank,
            }
            satisfy Ord(Task) { ord(a, b) => Nat/ord(a.rank, b.rank) }
            let tasks = [Task { rank = 2, id = 0 }, Task { rank = 1, id = 9 }];
            ${last}
            "#,
            last
        )
    };

    assert_eq!(
        run(&program(
            r#"print(Str/join(" ", List/map(List/sort_by(tasks, (a: Task, b: Task) => Ord/ord(a, b)), (t: Task) => Nat/to_str(t.id))))"#
        )),
        b"9 0"
    );
    let sorted = error(&program(
        r#"print(Nat/to_str(List/length(List/sort(tasks))))"#,
    ));
    assert!(sorted.contains("wanted: `Ord/Lawful(Task)`"), "{sorted}");
    let keyed = error(&program(
        r#"let m: Map(Task, Nat) = Map/of_list([(Task { rank = 1, id = 0 }, 0)]);
            print(Nat/to_str(Map/length(m)))"#,
    ));
    assert!(keyed.contains("wanted: `/std/Hash/Key(Task)`"), "{keyed}");
}

// `List` is lexicographic with the shorter prefix first, `none` sits below `some`, and `failure` below `success`; each is stated once in its module and read here through `Ord/ord`.
#[test]
fn lists_options_and_results_order_through_ord() {
    let source = r#"
        use /std/{Str, Nat, List, Option, Result, Ordering, Show, Bool}; use /std/ops/{Ord};
        let none: Option(Nat) = Option/none();
        let bad: Result(Str, Nat) = Result/failure("e");
        /std/print(Str/join(",", [
            Show/show(Ord/ord([1, 2], [1, 3])),
            Show/show(Ord/ord([1, 2], [1, 2])),
            Show/show(Ord/ord([1], [1, 0])),
            Show/show(Ord/ord(["b"], ["a", "z"])),
            Show/show(Ord/ord(none, Option/some(0))),
            Show/show(Ord/ord(Option/some(2), Option/some(1))),
            Show/show(Ord/ord(bad, Result/success(0))),
            Show/show(Ord/ord(Result/failure("a"), bad)),
            Bool/to_str([1, 2] < [2]),
            Bool/to_str(Option/some(1) >= none)
        ]))
        "#;

    assert_eq!(run(source), b"lt,eq,lt,gt,lt,gt,lt,lt,true,true");
}

// The trie is canonical, so two maps with the same entries are one map whatever order built them, and `Show` renders the entries in key order, each key as its own type shows it.
#[test]
fn maps_compare_and_show_by_their_entries() {
    let source = r#"
        use /std/{Str, Nat, Map, Show, Bool};
        let a: Map(Str, Nat) = Map/of_list([("x", 1), ("y", 2)]);
        let b: Map(Str, Nat) = Map/of_list([("y", 2), ("x", 1)]);
        let c: Map(Str, Nat) = Map/of_list([("x", 1), ("y", 3)]);
        /std/print(Str/join(" ", [Bool/to_str(a == b), Bool/to_str(a == c), Bool/to_str(a != c), Show/show(a)]))
        "#;

    assert_eq!(run(source), b"true false true {x: 1, y: 2}");
}
