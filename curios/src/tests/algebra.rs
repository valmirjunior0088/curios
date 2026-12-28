//! What an operation's steps decide beside the rows of the law suite: a step at an instance that opens more of them, a metavariable solved through one and through the packed-literal view, and a type that eliminates what a step decides — each through both checkers.

use crate::test_support::*;

// A step proved over bare variables holds at an instance whose substitution lets more steps be taken: `(x + 1) * y` at `x := a + 2`, `y := b + 1` is a product three more steps open, `x + 1 - (y + 1)` at `y := 2` a difference with no difference left in it, and two widened naturals at a sum and a literal one widened sum. The instantiated type and the one written meet only through what the substitution made.
#[test]
fn a_step_holds_at_an_instance_that_opens_more_of_them() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Int, Eq}
        def step(x: Nat, y: Nat) -> Eq()((x + 1) * y, y + x * y) => Eq/refl();
        def at_sums(a: Nat, b: Nat) -> Eq()((a + 3) * (b + 1), b + (b + (b + a * (b + 1))) + 3) => step(a + 2, b + 1);
        def shared(x: Nat, y: Nat) -> Eq()(x + 1 - (y + 1), x - y) => Eq/refl();
        def at_a_literal(a: Nat) -> Eq()(a + 5 - 3, a + 2) => shared(a + 4, 2);
        def widened(x: Nat, y: Nat) -> Eq()(Int/of_nat(x) + Int/of_nat(y), Int/of_nat(x + y)) => Eq/refl();
        def at_a_sum(a: Nat, b: Nat) -> Eq()(Int/of_nat(a + b + 1) + +2, Int/of_nat(a + b + 3)) => widened(a + b + 1, 2);
        /std/print("ok")
        "#),
        b"ok"
    );
}

// A metavariable is solved through the cancellation: `?n + 1` against `3` peels the shared floor and leaves `?n` against `2`, which solves it.
#[test]
fn a_metavariable_is_solved_through_the_cancellation() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Eq}
        def pred(@n: Nat, p: Eq()(n + 1, 3)) -> Nat => n;
        /std/print(Nat/to_str(pred(Eq/refl())))
        "#),
        b"2"
    );
}

// A metavariable is solved through the packed-literal view: `0x[h]` is `append(0x[], ?h)`, which no shape congruence relates to the folded literal `0x[7]`, so the elaborator splits the literal at the spine's known lengths and solves `?h` from the last byte. The certifier then sees the solution, and the two spellings agree by reduction.
#[test]
fn a_metavariable_is_solved_through_the_packed_literal_view() {
    assert_eq!(
        run(r#"
        use /std/{Byte, Bytes, Eq, Nat}
        def head(@h: Byte, p: Eq()(0x[7], 0x[h])) -> Byte => h;
        /std/print(Nat/to_str(Byte/to_nat(head(Eq/refl()))))
        "#),
        b"7"
    );
}

// The concatenation twin: `0x[h, ..t]` is the one-byte `append(0x[], ?h)` followed by `?t`. A symbolic head stops the prefix strip at once, so the view cuts the literal at the head's known length, the unknown tail taking the rest, and solves `?h` as `1` and `?t` as `0x[2, 3]`.
#[test]
fn a_metavariable_is_solved_as_the_rest_of_a_split_packed_literal() {
    assert_eq!(
        run(r#"
        use /std/{Byte, Bytes, Eq, Nat}
        def tail(@h: Byte, @t: Bytes, p: Eq()(0x[1, 2, 3], 0x[h, ..t])) -> Bytes => t;
        /std/print(Nat/to_str(Bytes/length(tail(Eq/refl()))))
        "#),
        b"2"
    );
}

// A scrutinee is read under the equations in force: in the true arm of `x < y`, the first operand of `(x < y) || c` is `true` by the arm's equation, so the disjunction steps to `true` and a match on it takes its true arm.
#[test]
fn a_scrutinee_is_read_under_an_arms_equation() {
    assert_eq!(
        run(r#"
        use /std/{Bool, Eq, Nat}
        def in_arm(x: Nat, y: Nat, c: Bool) -> Nat =>
            match x < y
            | true =>
                let e: Eq()(match (x < y) || c | true => 1 | false => 2 end, 1) = Eq/refl();
                1
            | false => 0
            end;
        /std/print(Nat/to_str(in_arm(1, 2, false)))
        "#),
        b"1"
    );
}
