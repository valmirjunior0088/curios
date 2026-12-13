//! The structure concepts of `/std/ops`: a semiring's laws, a ring's, and the order's laws stated over each, at `Nat` and `Int` and under a premise.

use crate::test_support::*;

// A field is one statement over the forms' dictionaries, so cited at a carrier it states that carrier's own operations and constants by computation: `0 - 1` is `-1` at `Int`, and `number(k)` is `Int/of_nat(k)`.
#[test]
fn a_law_cited_at_a_carrier_states_the_carriers_own() {
    let source = r#"
        use /std/{Nat, Int, Eq, print}
        use /std/Bool/{Holds}
        use /std/ops/{Semiring, Ring, OrderedSemiring, OrderedRing}
        pub let sum(a: Nat, b: Nat) -> Eq()(a + b, b + a) =>
            Semiring/add_comm(a, b);
        pub let unit(x: Int) -> Eq()(x + +0, x) =>
            Semiring/add_zero(x);
        pub let difference(x: Int, y: Int) -> Eq()(x - y, x + -1 * y) =>
            Ring/sub_eq(x, y);
        pub let widened(x: Int, k: Nat) -> Holds(x <= x + Int/of_nat(k)) =>
            OrderedSemiring/le_add_r(x, k);
        pub let truncated(a: Nat, b: Nat) -> Holds(a <= b + (a - b)) =>
            OrderedSemiring/le_add_sub(a, b);
        pub let left(a: Nat, b: Nat, c: Nat, p: Holds(a <= b + c)) -> Holds(a - b <= c) =>
            OrderedSemiring/sub_le(a, b, c, p);
        pub let across(x: Int, y: Int, z: Int, p: Holds(x <= y + z)) -> Holds(x - y <= z) =>
            OrderedSemiring/sub_le(x, y, z, p);
        pub let moved(x: Int, y: Int) -> Eq()(x <= y, +0 <= y - x) =>
            OrderedRing/le_sub_nonneg(x, y);
        print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// The order's concepts take the algebra they are stated over and hold no copy of it, so under a ring and its order every law is reached by one route, a ring beside an ordered semiring included, and a theorem over the premises is cited at a carrier.
#[test]
fn a_theorem_over_the_concepts_reaches_each_law_by_one_route() {
    let source = r#"
        use /std/{Int, Eq, print}
        use /std/Bool/{Holds}
        use /std/ops/{Add, Mul, Sub, Eql, Cmp, Number, Semiring, Ring, OrderedSemiring, OrderedRing}
        pub let ordered(
            @A: Type,
            use Add(A),
            use Mul(A),
            use Sub(A),
            use Number(A),
            use Eql(A),
            use Cmp(A),
            use Ring(A),
            use OrderedRing(A),
            x: A,
            y: A,
        ) -> {
            sum: Eq()(x + y, y + x),
            difference: Eq()(x - y, x + (0 - 1) * y),
            bound: Holds(x <= x),
            moved: Eq()(x <= y, 0 <= y - x),
        } =>
            (
                sum = Semiring/add_comm(x, y),
                difference = Ring/sub_eq(x, y),
                bound = OrderedSemiring/le_of_eq(Eq/refl()),
                moved = OrderedRing/le_sub_nonneg(x, y),
            );
        pub let beside(
            @A: Type,
            use Add(A),
            use Mul(A),
            use Sub(A),
            use Number(A),
            use Eql(A),
            use Cmp(A),
            use Ring(A),
            use OrderedSemiring(A),
            x: A,
            y: A,
        ) -> {sum: Eq()(x + y, y + x), bound: Holds(x <= x)} =>
            (sum = Semiring/add_comm(x, y), bound = OrderedSemiring/le_of_eq(Eq/refl()));
        pub let at_int(x: Int, y: Int) -> Eq()(x - y, x + -1 * y) =>
            ordered(x, y).difference;
        print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// The laws alone name no algebra: a premise of the ordered ring with no ring in scope has nothing to be stated over.
#[test]
fn an_orders_laws_are_refused_with_no_algebra_in_scope() {
    let source = r#"
        use /std/{Eq, print}
        use /std/ops/{Add, Mul, Sub, Eql, Cmp, Number, OrderedRing}
        pub let moved(
            @A: Type,
            use Add(A),
            use Mul(A),
            use Sub(A),
            use Number(A),
            use Eql(A),
            use Cmp(A),
            use OrderedRing(A),
            x: A,
            y: A,
        ) -> Eq()(x <= y, 0 <= y - x) =>
            OrderedRing/le_sub_nonneg(x, y);
        print("no")
        "#;
    let report = error(source);

    assert!(
        report.contains("no witness")
            && report.contains("wanted: `/std/ops/Ring(A)`")
            && report.contains("needed by `OrderedRing`"),
        "{report}"
    );
}

// The procedure's facts are over a carrier's own operations, so a law it cites is a field of the witness the table holds at the carrier, whose dictionaries those operations are: a dictionary a premise brings into scope at `Nat` or at `Int` is another's, and answers for nothing of a citation, at the carrier of the bound or at `Int`, where every sum is closed.
#[test]
fn a_bound_under_a_dictionary_premise_is_proved_by_the_carriers_own_laws() {
    let source = r#"
        use /std/{Nat, Int, prove, print}
        use /std/Bool/{Holds}
        use /std/ops/{Add, Cmp, Eql}
        pub let below(use Add(Nat), i: Nat, n: Nat, p: Holds(i < n)) -> Holds(i <= n) =>
            prove();
        pub let chained(
            use Eql(Nat),
            use Cmp(Nat),
            i: Nat,
            n: Nat,
            m: Nat,
            p: Holds(Nat/le(i, n)),
            q: Holds(Nat/le(n, m)),
        ) -> Holds(Nat/le(i, m)) =>
            prove();
        pub let widened(use Add(Int), i: Nat, n: Nat, p: Holds(Nat/lt(i, n))) -> Holds(Nat/le(i, n)) =>
            prove();
        print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}
