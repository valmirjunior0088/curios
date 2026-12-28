//! What a second match says of a recursion: a match on a value another arm, an index or a computation already says the case of is written as its arm, and the names its parts are given are what a call hands on. Whether the recursion is shown to end follows neither from the order of the matches nor from whether an arm that never runs is written.

use crate::tests::rules::test_support::*;

/// `wrap(k)` is a call, which the size order holds nothing below, so `j` is below `n` only as the `k` the call computes to; and `b` is `a`, which is below `x` where `b` is below `r.y`. With every arm written nothing computes the scrutinee at first, and the recursion is attempted again with it computed.
#[test]
fn a_recursion_past_an_arm_that_never_runs_is_shown_to_end_with_the_arm_written() {
    let program = control(
        r#"
        use /std/{Nat, Option, Eq}

        let wrap(n: Nat) -> Option(Nat) => Option/some(n);
        let g(n: Nat) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => match wrap(k) | none() => 0 | some(j) => g(j) + 1 end
            end;

        induct T: Type | leaf() | node(sub: T) end
        struct R(x: T): pub Type { y: T, e: Eq()(x, y) }
        let h(x: T, r: R(x)) -> Nat =>
            let refl() = r.e;
            match x
            | leaf() => 0
            | node(a) => match r.y | leaf() => 0 | node(b) => h(b, R { y = b, e = Eq/refl() }) + 1 end
            end;

        let one = T/node(T/leaf());
        /std/print(Nat/to_str(g(5) + h(one, R { y = one, e = Eq/refl() })))
        "#,
        b"6",
    );

    program.edited(
        &[
            ("| none() => 0 | some(j)", "| some(j)"),
            ("match r.y | leaf() => 0 | node(b)", "match r.y | node(b)"),
        ],
        b"6",
    );
    program.loops("/g", &[("g(j) + 1", "g(k + 1) + 1")]).loops(
        "/h",
        &[("h(b, R { y = b, e = Eq/refl() }) + 1", "h(x, r) + 1")],
    );
}
