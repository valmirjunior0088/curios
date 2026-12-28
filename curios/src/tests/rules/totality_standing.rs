//! What a binder standing for another establishes of it: a lambda's binder applied on the spot stands for its argument, so what an arm rules of the binder it rules of the argument where the binder stands for it bare, nowhere else, and only while the arm stands.

use super::test_support::*;

// A lambda applied on the spot to a `let`-bound local stands for what the `let` stands for, as every graded call reads the local: `u` is `n`, so the arm on `x` takes `n` apart, and `f(k)`, and `g(x - 1)` past a default, descend. Each loop hands back `x` itself, which is `n` again.
#[test]
fn a_lambda_applied_to_a_let_bound_local_stands_for_what_the_let_stands_for() {
    control(
        r#"
        use /std/{Nat, Bool}

        def f(n: Nat) -> Bool =>
            let u = n;
            ((x: Nat) => match x | 0 => false | k + 1 => f(k) end)(u);

        def g(n: Nat) -> Bool =>
            let u = n;
            ((x: Nat) => match x | 0 => false | _ => g(x - 1) end)(u);

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops("/f", &[("| k + 1 => f(k) end", "| k + 1 => f(x) end")])
    .loops("/g", &[("| _ => g(x - 1) end", "| _ => g(x) end")]);
}

// Zero ruled out of a lambda's binder is ruled out of what it stands for only where it stands for it bare. Applied on the spot to `n + 1`, the binder is a successor, which a dispatch's default rules zero out of whatever `n` is, so `n - 1` past it is at most `n`, and at `0` the call hands `f` its own argument. The control applies the lambda to `n`, which the default then rules zero out of, so the call descends.
#[test]
fn zero_ruled_out_of_a_binder_standing_for_a_successor_is_ruled_out_of_no_parameter() {
    control(
        r#"
        use /std/{Nat, Bool}

        def f(n : Nat) -> Bool =>
            ((x : Nat) => match x | 0 => false | _ => f(n - 1) end)(n);

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops("/f", &[("end)(n);", "end)(n + 1);")]);
}

// What an arm establishes of a lambda's binder, and so of the parameter the binder stands for, leaves with the arm: past a `let` whose value split the binder, the parameter is neither the nonzero a default ruled nor the successor a `k + 1` arm read, so `n - 1` there is at most `n`, and at `0` the call hands `g` its own argument. Each control makes the call inside the arm, where it descends.
#[test]
fn what_an_arm_establishes_of_an_applied_lambdas_binder_leaves_with_the_arm() {
    control(
        r#"
        use /std/{Nat, Bool}

        def g(n : Nat) -> Bool =>
            ((x : Nat) =>
                let b : Bool = match x | 0 => false | _ => g(n - 1) end;
                match b | true => false | false => false end)(n);

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/g",
        &[
            ("| _ => g(n - 1) end;", "| _ => true end;"),
            ("| false => false end)(n);", "| false => g(n - 1) end)(n);"),
        ],
    );
    control(
        r#"
        use /std/{Nat, Bool}

        def h(n : Nat) -> Bool =>
            ((x : Nat) =>
                let b : Bool = match x | 0 => false | k + 1 => h(n - 1) end;
                match b | true => false | false => false end)(n);

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/h",
        &[
            ("| k + 1 => h(n - 1) end;", "| k + 1 => true end;"),
            ("| false => false end)(n);", "| false => h(n - 1) end)(n);"),
        ],
    );
}

// An arm's case stands for the scrutinee as a graded call reads it, a variable an index inversion solved standing as written: under `q`'s arm, whose inversion solved `t` to `k`, `match t` takes `t` apart, so `direct(j, …)` descends, as matching `t` before `q` does. The loop hands `t` back.
#[test]
fn an_arm_after_an_inversion_takes_apart_the_variable_a_call_names() {
    control(
        r#"
        use /std/{Nat, Bool}

        induct Q: (Nat) -> Type
        | c(k: Nat): (k)
        end

        def direct(t: Nat, q: Q(t)) -> Bool =>
            match q
            | c(k) =>
                match t
                | 0 => false
                | j + 1 => direct(j, Q/c(j))
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/direct",
        &[(
            "| j + 1 => direct(j, Q/c(j))",
            "| j + 1 => direct(t, Q/c(t))",
        )],
    );
}

// A guard reads its comparison as a graded call reads it, as an arm's case does: under `q`'s arm, whose inversion solved `t` to `k`, `match t == 0` rules zero out of `t`, so `guarded(t - 1, …)` on its `false` arm descends. The loop hands `t` back.
#[test]
fn a_guard_after_an_inversion_rules_zero_out_of_the_variable_a_call_names() {
    control(
        r#"
        use /std/{Nat, Bool}

        induct Q: (Nat) -> Type
        | c(k: Nat): (k)
        end

        def guarded(t: Nat, q: Q(t)) -> Bool =>
            match q
            | c(k) =>
                match t == 0
                | true => false
                | false => guarded(t - 1, Q/c(t - 1))
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/guarded",
        &[(
            "| false => guarded(t - 1, Q/c(t - 1))",
            "| false => guarded(t, Q/c(t))",
        )],
    );
}

// A binder an arm types again goes on standing for its argument: `x` stands for `t`, and the arm on `t` solves `n`, which `x`'s type names, so `x` is assumed again at the arm's type before the match on it, whose `below` is `t`'s. The loop hands `t` back.
#[test]
fn a_binder_an_arm_types_again_goes_on_standing_for_its_argument() {
    control(
        r#"
        use /std/{Nat}

        induct Tree: (Nat) -> Type
        | leaf(): (0)
        | node(n: Nat, below: Tree(n)): (n + 1)
        end

        def size(n: Nat, t: Tree(n)) -> Nat =>
            ((x: Tree(n)) =>
                match t
                | leaf() => 0
                | node(_, _) => match x | node(m, below) => size(m, below) + 1 end
                end)(t);

        /std/print(Nat/to_str(size(1, Tree/node(0, Tree/leaf()))))
        "#,
        b"1",
    )
    .loops("/size", &[("size(m, below) + 1", "size(n, t) + 1")]);
}
