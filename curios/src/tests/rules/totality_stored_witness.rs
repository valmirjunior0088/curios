//! A witness read off another that holds it as a superclass: resolution fills the slot with the group's own member, which the witness stores.
//!
//! The rule is the totality decision's, *A call is read off a path* (`documentation/design/soundness/totality-of-the-erased-program.md`). `Below` stands beneath `Rank` as a comparison does beneath an order, and `law` states the one is read off the other, an equation of two methods that holds only where their group unfolds.

use {super::test_support::*, curios_common::fill};

/// `Below` and `Rank` over `key`, declared by `declared`, `Rank`'s method being `rank`, and the law that the one's method is read off the other's.
fn witnesses(declared: &str, key: &str, rank: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool, Eq, List}

        concept Below(A: Type): Type { below(A, A) -> Bool }

        concept Rank(A: Type): Type { use Below(A), rank(A, A) -> Nat }

        let ranked(@A: Type, use Rank(A), xs: List(A), ys: List(A)) -> Nat =>
            match xs
            | [] => 0
            | [x, ..xt] =>
                match ys
                | [] => 1
                | [y, ..yt] => Rank/rank(x, y) + ranked(xt, yt)
                end
            end;

        satisfy (@A: Type, use Rank(A)) -> Below(List(A)) {
            below(a, b) => Rank/rank(a, b) == 0,
        }
        satisfy (@A: Type, use Rank(A)) -> Rank(List(A)) {
            rank(xs, ys) => ranked(xs, ys),
        }

        ${declared}

        satisfy Below(${key}) { below(a, b) => Rank/rank(a, b) == 0 }
        satisfy Rank(${key}) { rank(a, b) => ${rank} }

        let law(a: ${key}, b: ${key}) -> Eq()(Below/below(a, b), Rank/rank(a, b) == 0) => Eq/refl();

        let Small(a: ${key}, b: ${key}) -> /std/Bool/True =>
            match Below/below(a, b) | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

        /std/print("ok")
        "#,
        declared,
        key,
        rank,
    )
}

/// The witnesses over `key` are accepted with their law, and each of `loops`, an edit of `rank` with the law left out, is refused by both checkers where `Small` reaches it.
fn read_off(declared: &str, key: &str, rank: &str, loops: &[(&str, &str)]) {
    let accepted = control(&witnesses(declared, key, rank), b"ok");
    let law = fill!(
        "let law(a: ${key}, b: ${key}) -> Eq()(Below/below(a, b), Rank/rank(a, b) == 0) => Eq/refl();",
        key,
    );
    for edit in loops {
        accepted
            .refused(&[*edit, (law.as_str(), "")])
            .by_elaborator_in("/Small", |error| {
                matches!(error, curios_elab::Error::PartialInErasedPosition { .. })
            })
            .by_certifier_in("/Small", |error| {
                matches!(error, curios_cert::Error::NotTotal { .. })
            });
    }
}

// A witness read off another that holds it proves its law over a type that does not recurse, its method its own or the container's.
#[test]
fn a_witness_read_off_its_holder_proves_its_law_over_a_structure() {
    read_off("struct Point: Type { x: Nat }", "Point", "a.x + b.x", &[]);
    read_off(
        "struct Point: Type { x: Nat }\n\n        satisfy Below(Point) { below(a, b) => Rank/rank(a, b) == 0 }\n        satisfy Rank(Point) { rank(a, b) => a.x + b.x }\n\n        struct Points: Type { all: List(Point) }",
        "Points",
        "Rank/rank(a.all, b.all)",
        &[],
    );
}

// A recursive type's witness proves its law where its method descends, by its own method and by the superclass's, which the recursion reaches through the slot that stores it. The refusals call either at the arguments themselves.
#[test]
fn a_witness_read_off_its_holder_proves_its_law_over_a_recursive_type() {
    let tree = "induct Tree: Type\n        | leaf(Nat)\n        | node(Tree, Tree)\n        end";
    let rank = |node: &str| {
        fill!(
            "match a | leaf(n) => match b | leaf(m) => n + m | node(_, _) => 1 end | node(l, r) => match b | leaf(_) => 1 | node(s, t) => ${node} end end",
            node,
        )
    };
    let own = "Rank/rank(l, s) + Rank/rank(r, t)";
    read_off(
        tree,
        "Tree",
        &rank(own),
        &[(own, "Rank/rank(a, b) + Rank/rank(r, t)")],
    );
    let beneath = "match Below/below(l, s) | true => 0 | false => Rank/rank(r, t) end";
    read_off(
        tree,
        "Tree",
        &rank(beneath),
        &[(
            beneath,
            "match Below/below(a, b) | true => 0 | false => Rank/rank(r, t) end",
        )],
    );
}

// A type nested through a container proves its law where the container's witness applies the type's below its argument, by the container's method and by the method of the witness it stores. The refusals hand either a list built around the arguments themselves.
#[test]
fn a_witness_read_off_its_holder_proves_its_law_over_a_type_nested_in_a_container() {
    let rose = "induct Rose: Type\n        | rose(Nat, List(Rose))\n        end";
    let rank = |nested: &str| {
        fill!(
            "match a | rose(n, xs) => match b | rose(m, ys) => n + m + ${nested} end end",
            nested,
        )
    };
    let own = "Rank/rank(xs, ys)";
    read_off(rose, "Rose", &rank(own), &[(own, "Rank/rank([a], [b])")]);
    let beneath = "match Below/below(xs, ys) | true => 0 | false => 1 end";
    read_off(
        rose,
        "Rose",
        &rank(beneath),
        &[(
            beneath,
            "match Below/below([a], [b]) | true => 0 | false => 1 end",
        )],
    );
}

// A container's witness read off its holder proves its law under its premise, which what it stores hands on: the law is stated over the list itself, whose pair a point's witnesses are handed to. The refusal has the container's own method call itself at its arguments.
#[test]
fn a_containers_witness_read_off_its_holder_proves_its_law_under_its_premise() {
    let over_lists = witnesses("struct Point: Type { x: Nat }", "Point", "a.x + b.x")
        .replace("(a: Point, b: Point)", "(a: List(Point), b: List(Point))");
    control(&over_lists, b"ok")
        .refused(&[
            (
                "rank(xs, ys) => ranked(xs, ys)",
                "rank(xs, ys) => Rank/rank(xs, ys)",
            ),
            (
                "let law(a: List(Point), b: List(Point)) -> Eq()(Below/below(a, b), Rank/rank(a, b) == 0) => Eq/refl();",
                "",
            ),
        ])
        .by_elaborator_in("/Small", |error| {
            matches!(error, curios_elab::Error::PartialInErasedPosition { .. })
        })
        .by_certifier_in("/Small", |error| {
            matches!(error, curios_cert::Error::NotTotal { .. })
        });
}
