//! The per-declaration reduction budget, at both edges.
//!
//! A budget is a refusal about cost rather than about meaning, so each row is a pair in spirit: a computation the default budget affords, and one no budget should. A regression here shows up as a program that used to compile and now cannot, or as one that spends unboundedly before saying so.

use {crate::test_support::*, curios_common::fill, curios_core::DEFAULT_BUDGET};

/// A recursion a type calls at a literal is run by the checker, and refused where the budget does not reach its last round. Control: the same budget takes the program at one round, so what is refused is the thousand and nothing the program holds beside them.
#[test]
fn a_recursion_in_a_type_is_refused_within_a_small_budget() {
    let program = |rounds: &str, length: &str| {
        fill!(
            r#"
            use /std/{Nat, Byte, Bytes, Eq}
            def widen(t: Byte, n: Nat, acc: Bytes) -> Bytes =>
                match n | 0 => acc | _ => widen(t, n - 1, 0x[..acc, t]) end;
            def held: Eq()(Bytes/length(widen(1, ${rounds}, 0x[1, 1])), ${length}) = Eq/refl();
            /std/print("ok")
            "#,
            rounds,
            length
        )
    };

    assert_eq!(typecheck_within(40_000, &program("1", "3")), Ok(()));
    let refusal = typecheck_within(40_000, &program("1000", "1002"))
        .expect_err("a thousand rounds take more than one does");
    assert!(refusal.contains("budget spent"), "{refusal}");
}

/// `body` over `slow`, a recursion of as many rounds as it is handed, and `Ty`, a type that a `Bool` decides.
fn over_a_type_a_value_decides(body: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool, Str, prove}
        use /std/Bool/{Holds}
        def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
        def Row(b: Bool) -> Type => match b | true => Nat | false => Str end;
        def Pair(b: Bool) -> Type => match b | true => Nat | false => {Nat, Nat} end;
        def Act(b: Bool) -> Type => match b | true => Nat | false => (Nat) -> Nat end;
        def Ty(b: Bool) -> Type => match b | true => Nat | false => Bool end;
        def Of(b: Bool, _A: Type) -> Type => match b | true => Nat | false => Bool end;
        ${body}
        /std/print("ok")
        "#,
        body
    )
}

/// A parameter and an answer at a type long to compute are declared, judged and erased with the type uncomputed, since nothing asked of them turns on which type it is, one computed by a definition generic in a level among them, whose two writings are apart in it. Control: a value given at the type turns on it, and the same budget is spent.
#[test]
fn a_type_long_to_compute_is_computed_only_where_a_value_is_given_at_it() {
    for accepted in [
        "def hand(p: Ty(Nat/eql(slow(100000000), 0))) -> Nat => 0;",
        "def S: Type = Ty(Nat/eql(slow(100000000), 0));",
        "def S: Type = Ty(Nat/eql(slow(100000000), 0)); def hand(p: S) -> Nat => 0;",
        "def hand(p: Of(Nat/eql(slow(100000000), 0), Nat)) -> Nat => 0;",
        "def hand(p: Row(Nat/eql(slow(100000000), 0))) -> Nat => 0;",
        "def hand(p: Pair(Nat/eql(slow(100000000), 0))) -> Nat => 0;",
        "def hand(p: Act(Nat/eql(slow(100000000), 0))) -> Nat => 0;",
        "def same(p: Ty(Nat/eql(slow(100000000), 0))) -> Ty(Nat/eql(slow(100000000), 0)) => p;",
    ] {
        assert_eq!(
            typecheck_within(200_000, &over_a_type_a_value_decides(accepted)),
            Ok(()),
            "{accepted}"
        );
    }

    let given = "def given: Ty(Nat/eql(slow(100000000), 0)) = 0;";
    let refused = typecheck_within(200_000, &over_a_type_a_value_decides(given))
        .expect_err("which type it is has to be computed");
    assert!(refused.contains("budget spent"), "{refused}");
}

/// A hole takes the term it is met with as that is written, however long the term takes to compute: the proposition `prove()` is asked for, and the type of a parameter that states none. Controls: a proof that turns on what the computation answers, and a value given at the type, each spend the same budget.
#[test]
fn a_hole_takes_a_term_long_to_compute_as_it_is_written() {
    for accepted in [
        "def same() -> Holds(slow(100000000) == slow(100000000)) => prove();",
        "def back: (n: Nat, x: Ty(slow(100000000) == 0)) -> Ty(slow(100000000) == 0) = (n, x) => x;",
    ] {
        assert_eq!(
            typecheck_within(200_000, &over_a_type_a_value_decides(accepted)),
            Ok(()),
            "{accepted}"
        );
    }

    for spent in [
        "def zero() -> Holds(slow(100000000) == 0) => prove();",
        "def given: Ty(slow(100000000) == 0) = 0;",
    ] {
        let refused = typecheck_within(200_000, &over_a_type_a_value_decides(spent))
            .expect_err("what the computation answers has to be known");
        assert!(refused.contains("budget spent"), "{spent}: {refused}");
    }
}

/// A recursion at a literal depth over an accumulator each round names twice, whose every reduct is a line of nodes and an exponential tree: it elaborates, compiles, and runs within the default budget, `Term::any_metavar` visiting a shared subterm once, as curios-core's `any_metavar_visits_a_shared_subterm_once` pins. The program runs it and no type does, so its rounds are none of the checker's work.
#[test]
fn a_literal_depth_packed_recursion_compiles_within_the_default_budget() {
    let source = r#"
        use /std/{Nat, List, Byte, Bytes, Str, Proc}
        def widen(t: Byte, n: Nat, acc: Bytes) -> Bytes =>
            match n | 0 => acc | _ => widen(t, n - 1, 0x[..acc, t]) end;
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            let t: Byte = match taint == 0 | true => 1 | false => 0 end;
            let grown = 0x[t, 1];
            let wide = widen(t, 30, grown);
            match Bytes/length(wide) == 32
            | true => /std/print("ok\n")
            | false => /std/print("bad\n")
            end;
        entry()
        "#;
    assert_eq!(run(source), b"ok\n");
}

/// Acceptance is upward closed in the budget: a program one budget accepts, every larger budget accepts, and what a smaller one refuses it refuses for the budget.
///
/// Nothing in `spend`'s type says so. What holds it is that running out never *selects* anything (`documentation/design/soundness/the-soundness-board.md`): both checkers zero the remainder on the refusal and every exhaustion propagates, so a run under a larger budget replays a smaller one step for step up to the smaller one's first exhaustion. That is an argument from reading the sites that catch a reduction error, and this is what would see it fail: a fallback taken *because* the budget ran dry, going on to accept, shows up as a rung that accepts below one that refuses, or as a refusal that names no budget.
///
/// Each program is marginal for a different reason, so that the ladder crosses each mechanism's own threshold rather than one: a recursion over an accumulator that a type runs, guards whose bounds are proved, a type that is itself a recursion, unfolded to its end, and a proof closed by evaluating its subject. **Each is first accepted on a rung above a program that computes nothing**, which has a floor of its own: a program that shares that rung would put only that floor to the property.
///
/// Every rung is compiled, the ones past the first acceptance included: the floor measurements in `reduction` walk the same ladder and stop at the first budget that accepts, which is reading a floor off the very property this asserts.
#[test]
fn acceptance_is_upward_closed_in_the_budget() {
    let programs = [
        (
            "a recursion over an accumulator, run by a type",
            r#"
            use /std/{Nat, Byte, Bytes, Eq}
            def widen(t: Byte, n: Nat, acc: Bytes) -> Bytes =>
                match n | 0 => acc | _ => widen(t, n - 1, 0x[..acc, t]) end;
            def held: Eq()(Bytes/length(widen(1, 1000, 0x[1, 1])), 1002) = Eq/refl();
            /std/print("ok")
            "#,
        ),
        (
            "guards discharging window bounds",
            r#"
            use /std/{Str, Bytes, Nat}
            def head(b : Bytes) -> Bytes =>
                match 10 <= Bytes/length(b) | true => Bytes/slice(b, 0, 10) | false => 0x[] end;
            def interior(b : Bytes, k : Nat) -> Bytes =>
                match 1 + k <= Bytes/length(b) | true => Bytes/slice(b, 1, k) | false => 0x[] end;
            let named = 0x[0x61, 0x62, 0x63];
            let over_a_definition(k : Nat) -> Bytes =>
                match 1 + k <= Bytes/length(named)
                | true => Bytes/slice(named, 1, k)
                | false => 0x[]
                end;
            /std/print("ok")
            "#,
        ),
        (
            "a type that is a recursion descending by division",
            r#"
            use /std/{Nat}
            def Good(n : Nat) -> Type =>
                match n
                | 0 => {}
                | _ => Good(n / 2)
                end;
            def held : Good(Nat/pow(2, 1000)) = ();
            /std/print("ok")
            "#,
        ),
        (
            "a proof closed by evaluating its subject",
            r#"
            use /std/{Nat, Eq}
            def sum(n : Nat) -> Nat =>
                match n
                | 0 => 0
                | p + 1 => sum(p) + p
                end;
            def _held : Eq()(sum(200), 19900) = Eq/refl();
            /std/print("ok")
            "#,
        ),
    ];

    let ladder = std::iter::successors(Some(1024u64), |budget| budget.checked_mul(2))
        .take_while(|budget| *budget < DEFAULT_BUDGET)
        .chain([DEFAULT_BUDGET])
        .collect::<Vec<_>>();

    let floor = |label: &str, source: &str| {
        let mut accepted_at = None;

        for budget in &ladder {
            match (typecheck_within(*budget, source), accepted_at) {
                (Ok(()), None) => accepted_at = Some(*budget),
                (Ok(()), Some(_)) => {}
                // Either checker may be the one whose budget a rung falls short of, and says so alike.
                (Err(refusal), None) => assert!(
                    refusal.contains("budget spent"),
                    "{label}, at {budget}: refused below its first acceptance for something other than the budget:\n{refusal}",
                ),
                (Err(refusal), Some(floor)) => panic!(
                    "{label}: accepted at {floor} and refused at the larger {budget}:\n{refusal}"
                ),
            }
        }

        accepted_at.unwrap_or_else(|| panic!("{label}: refused by the default budget"))
    };

    let plain = floor("a program that computes nothing", "/std/print(\"ok\")");
    for (label, source) in programs {
        let floor = floor(label, source);
        assert!(
            floor > plain,
            "{label}: first accepted at {floor}, and a program that computes nothing at {plain}, so the ladder crossed no threshold of its own",
        );
    }
}
