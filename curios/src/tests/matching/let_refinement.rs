//! What an arm learns of a let-bound scrutinee, through its definition and a chain of them, and a guard meeting itself through a definition.

use {crate::test_support::*, curios_common::fill};

// === A scrutinee bound by `let` ===============================================
//
// The certifier reads a `let`-bound scrutinee by value, so what it matches on is the binding's definition, and it refines that. The elaborator binds the name to its definition and refines the definition alone, in both arms, whatever the scrutinee's type: the name is read through it, and so is a metavariable solved against the name, `refl`'s implicit below, which is stored as the definition.

#[test]
fn a_let_bound_scrutinee_is_refined_through_its_definition() {
    let source = r#"
        use /std/{Nat, Eq}
        let f(x: Nat) -> Nat =>
            let y: Nat = x;
            match y
            | 0 => let _zero: Eq()(y, 0) = Eq/refl(); 0
            | xp + 1 =>
                let _same: Eq()(y, y) = Eq/refl();
                let _successor: Eq()(y, xp + 1) = Eq/refl();
                let _definition: Eq()(x, xp + 1) = Eq/refl(@Nat, @(xp + 1));
                xp
            end;
        /std/print(Nat/to_str(f(5)))
        "#;
    assert_eq!(run(source), b"4");
}

#[test]
fn a_let_bound_boolean_scrutinee_is_refined_through_its_definition() {
    let source = r#"
        use /std/{Bool, Eq, Str}
        let f(b: Bool) -> Str =>
            let c: Bool = b;
            match c
            | true => let _: Eq()(c, true) = Eq/refl(); "yes"
            | false => let _: Eq()(c, false) = Eq/refl(); "no"
            end;
        /std/print(f(true))
        "#;
    assert_eq!(run(source), b"yes");
}

// The ambient path, where the arm is checked against the expected type with the scrutinee standing for its case.
#[test]
fn a_let_bound_inductive_scrutinee_is_refined_through_its_definition() {
    let source = r#"
        use /std/{Nat, Eq, Option}
        let f(o: Option(Nat)) -> Nat =>
            let p: Option(Nat) = o;
            match p
            | some(v) => let _: Eq()(p, Option/some(v)) = Eq/refl(); v
            | none() => 0
            end;
        /std/print(Nat/to_str(f(Option/some(7))))
        "#;
    assert_eq!(run(source), b"7");
}

#[test]
fn a_chain_of_lets_is_refined_to_its_end() {
    let source = r#"
        use /std/{Nat, Eq}
        let f(x: Nat) -> Nat =>
            let y: Nat = x;
            let z: Nat = y;
            match z
            | 0 => 0
            | zp + 1 =>
                let _: Eq()(z, z) = Eq/refl();
                let _: Eq()(x, zp + 1) = Eq/refl(@Nat, @(zp + 1));
                zp
            end;
        /std/print(Nat/to_str(f(3)))
        "#;
    assert_eq!(run(source), b"2");
}

// A definition that is itself a stuck expression is refined under its own spelling, as the certifier's case equation for the substituted scrutinee is.
#[test]
fn a_let_bound_expression_scrutinee_is_refined_through_its_definition() {
    let source = r#"
        use /std/{Nat, Eq}
        let count(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => count(k) + 1 end;
        let f(x: Nat) -> Nat =>
            let y: Nat = count(x);
            match y
            | 0 => 0
            | yp + 1 => let _: Eq()(y, y) = Eq/refl(); yp
            end;
        /std/print(Nat/to_str(f(3)))
        "#;
    assert_eq!(run(source), b"2");
}

// A scrutinee projected from a `let`-bound base — a tuple's field, the code a character dispatch reads, the bytes a string dispatch reads — is refined through the projection of the base's definition too, which is what the certifier, reading the base by value, matches on: the arm's fact spelled over the definition holds where the one over the name does.
#[test]
fn a_projection_of_a_let_bound_scrutinee_is_refined_through_its_definition() {
    let source = r#"
        use /std/{Nat, Char, Str, List}
        use /std/Bool/{True, Holds}

        let pair(n: Nat, g: (Nat) -> {Nat, Nat}) -> Nat =>
            let p = g(n);
            match p
            | (3, _) =>
                let _: Holds(p.0 == 3) = True/qed();
                let _: Holds(g(n).0 == 3) = True/qed();
                0
            | _ => 1
            end;

        let character(n: Nat, g: (Nat) -> Char) -> Nat =>
            let c = g(n);
            match c
            | 'a' =>
                let _: Holds(Char/to_nat(g(n)) == 97) = True/qed();
                let _: Holds(g(n) == 'a') = True/qed();
                0
            | _ => 1
            end;

        let string(n: Nat, g: (Nat) -> Str) -> Nat =>
            let s = g(n);
            match s
            | "a" =>
                let _: Holds(g(n) == "a") = True/qed();
                0
            | _ => 1
            end;

        /std/print(Str/join(List/map([pair(0, (m) => (3, m)), character(0, (m) => 'a'), string(0, (m) => "b")], Nat/to_str), " "))
        "#;
    assert_eq!(run(source), b"0 0 1");
}

// A guard meets itself inside a definition that spells it over a `let`. `outside` binds `n` to `Byte/to_nat(c)` and guards on `Bool/not(Nat/in_range(n, lo, hi))`; the arm refines the same guard spelled over `Byte/to_nat(c)`. The reducer substitutes a `let` as the certifier does, so the unfolded guard is the arm's own spelling rather than one over a fresh name the arm's key never mentions.
#[test]
fn a_guard_meets_itself_through_a_definition_that_binds_its_operand() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Byte, Bool, Eq}
        let outside(c: Byte, lo: Nat, hi: Nat) -> Bool =>
            let n = Byte/to_nat(c);
            match | Bool/not(Nat/in_range(n, lo, hi)) => false | _ => true end;
        let _inside(c: Byte, lo: Nat, hi: Nat) -> Nat =>
            match Bool/not(Nat/in_range(Byte/to_nat(c), lo, hi))
            | true => 0
            | false => let _: Eq()(outside(c, lo, hi), true) = Eq/refl(); 1
            end;
        /std/print("ok")
        "#),
        b"ok"
    );
}

// A guard written over the arm's own `let` meets the same guard reached through a definition that spells the value. The arm binds `n` to `Byte/to_nat(c)` and guards on `Bool/not(Nat/in_range(n, lo, hi))`; `outside` spells that guard over `Byte/to_nat(c)` itself. The certifier substitutes `n` before it records the arm's equation, and the elaborator keys the equation by that spelling.
#[test]
fn a_guard_over_a_let_meets_itself_spelled_over_the_value() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Byte, Bool, Eq}
        let outside(c: Byte, lo: Nat, hi: Nat) -> Bool =>
            match | Bool/not(Nat/in_range(Byte/to_nat(c), lo, hi)) => false | _ => true end;
        let _inside(c: Byte, lo: Nat, hi: Nat) -> Nat =>
            let n = Byte/to_nat(c);
            match Bool/not(Nat/in_range(n, lo, hi))
            | true => 0
            | false => let _: Eq()(outside(c, lo, hi), true) = Eq/refl(); 1
            end;
        /std/print("ok")
        "#),
        b"ok"
    );
}

// Both sides of the guard spelled over a `let`: the arm's own, and the one inside `outside`, which is how `/std/Str/utf8/step` binds the byte it reads and how a proof walking its guards names it. Each side's `let` is met the way the certifier meets it — the definition's by substitution, the arm's by the equation's key — so they meet.
#[test]
fn a_guard_over_a_let_meets_a_definition_that_binds_its_own() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Byte, Bool, Eq}
        let outside(c: Byte, lo: Nat, hi: Nat) -> Bool =>
            let n = Byte/to_nat(c);
            match | Bool/not(Nat/in_range(n, lo, hi)) => false | _ => true end;
        let _inside(c: Byte, lo: Nat, hi: Nat) -> Nat =>
            let m = Byte/to_nat(c);
            match Bool/not(Nat/in_range(m, lo, hi))
            | true => 0
            | false => let _: Eq()(outside(c, lo, hi), true) = Eq/refl(); 1
            end;
        /std/print("ok")
        "#),
        b"ok"
    );
}

// A guard over a local definition answers a term written over the definition's value. The certifier reads the guard by value, so `Nat/in_range(m, 240, 244)` is its scrutinee as the certifier holds it; the elaborator's key is that spelling, and it meets the term at the guard's reduced spelling. The control is the guard written over `m` itself. `curios-elab`'s `reduce::question_tests` holds the filter under this name.
#[test]
fn a_guard_over_a_local_definition_answers_a_term_over_its_value() {
    for guard in [
        "let n = m + 0; match Nat/in_range(n, 240, 244)",
        "match Nat/in_range(m, 240, 244)",
    ] {
        let source = fill!(
            r#"
        use /std/{Nat, Str}
        use /std/Bool/{Holds, True}

        let ranged(m : Nat) -> Str =>
            ${guard}
            | true =>
                let _ : Holds(240 <= m) = Nat/le/of_in_range(m, 240, 244, True/qed()).low;
                "inside"
            | false => "outside"
            end;

        /std/print(ranged(242))
        "#,
            guard
        );

        assert_eq!(run(&source), b"inside", "{guard}");
    }
}

// An arm over a projection of a projection of a `let`-bound scrutinee refines the same chain over the definition, as the certifier, reading the scrutinee by value, matches on it: a nested tuple pattern matches `p.0.1`, and a character inside a tuple matches `p.0.code`, so each arm's fact holds of `g(n)`'s projection as of `p`'s.
#[test]
fn a_nested_projection_of_a_let_bound_scrutinee_is_refined_through_its_definition() {
    assert_eq!(
        run(r#"
            use /std/{Nat, Char}
            use /std/Bool/{True, Holds}

            let nested(n: Nat, g: (Nat) -> {{Nat, Nat}, Nat}) -> Nat =>
                let p = g(n);
                match p
                | ((_, 3), _) =>
                    let _: Holds(p.0.1 == 3) = True/qed();
                    let _: Holds(g(n).0.1 == 3) = True/qed();
                    0
                | _ => 1
                end;

            let chars(n: Nat, g: (Nat) -> {Char, Nat}) -> Nat =>
                let p = g(n);
                match p
                | ('a', _) =>
                    let _: Holds(p.0 == 'a') = True/qed();
                    let _: Holds(g(n).0 == 'a') = True/qed();
                    0
                | _ => 1
                end;

            /std/print(Nat/to_str(nested(0, (m) => ((m, 3), m)) + chars(0, (m) => ('a', m))))
            "#),
        b"0"
    );
}

/// An arm on what a `let` names moves a guard over the `let` with it: the guard is held by value, so the case's solution reaches it.
#[test]
fn an_arm_on_what_a_let_names_moves_a_guard_over_the_let() {
    let source = r#"
        use /std/{Nat, Bool, List}
        use /std/Bool/{Holds}

        let told(b: Bool, @_: Holds(b)) -> Nat => 1;
        let number(m: Nat) -> Nat =>
            let x = m;
            match x < 3 | true => match m | 0 => 1 | _ + 1 => told(m < 4) end | false => 0 end;
        let list(xs: List(Nat), i: Nat) -> Nat =>
            let n = List/length(xs);
            match i < n
            | true => match xs | [] => 0 | [_, ..t] => told(i < List/length(t) + 2) end
            | false => 0
            end;
        /std/print(Nat/to_str(number(2) + list([7, 8], 1)))
        "#;
    assert_eq!(run(source), b"2");
}

/// Two matches on one call are one, whichever name of its argument each match and the question are written under: a `let` is no second term. The part each names is the call's, and one past it is refused by the elaborator, as the certifier would refuse it.
#[test]
fn a_call_matched_twice_is_one_call_under_either_name_of_a_let() {
    // A function for each way to name the outer match, the inner one and the question.
    let program = |case: &str| {
        let mut functions = String::new();
        let mut calls = Vec::new();
        for (outer, inner) in [("t", "x"), ("x", "t"), ("x", "x"), ("t", "t")] {
            for asked in ["t", "x"] {
                let at = format!("at_{outer}{inner}{asked}");
                calls.push(format!("{at}((n) => n, 3)"));
                functions.push_str(&fill!(
                    r#"
                    let ${at}(f: (Nat) -> Nat, x: Nat) -> Nat =>
                        let t = x;
                        match f(${outer})
                        | 0 => 0
                        | u + 1 =>
                            match f(${inner})
                            | 0 => 0
                            | w + 1 => let _p: Eq()(f(${asked}), ${case} + 1) = Eq/refl(); 1
                            end
                        end;
                    "#,
                    at,
                    outer,
                    inner,
                    asked,
                    case
                ));
            }
        }
        let calls = calls.join(" + ");

        fill!(
            r#"
            use /std/{Nat, Eq}
            ${functions}
            /std/print(Nat/to_str(${calls}))
            "#,
            functions,
            calls
        )
    };

    for part in ["w", "u"] {
        assert_eq!(run(&program(part)), b"8");
    }
    let error = error(&program("u + 1"));
    assert!(
        error.matches("type mismatch").count() == 8 && !error.contains("certifier refusal"),
        "expected the elaborator to refuse each of the eight, got: {error}"
    );
}

/// A guard on a recursive call answers in its arm, the member standing in it by its name while its own body is checked. The control claims a bound the guard does not give.
#[test]
fn a_guard_on_a_recursive_call_answers_in_its_arm() {
    let program = |claimed: &str| {
        fill!(
            r#"
            use /std/{Nat}
            use /std/Bool/{Holds, True}
            let down(n: Nat) -> Nat =>
                match n
                | 0 => 0
                | k + 1 =>
                    match down(k) < 3
                    | true => let _p: Holds(${claimed}) = True/qed(); 1
                    | false => 2
                    end
                end;
            /std/print(Nat/to_str(down(2)))
            "#,
            claimed
        )
    };

    assert_eq!(run(&program("down(k) < 3")), b"1");
    let error = error(&program("down(k) < 2"));
    assert!(
        error.contains("type mismatch")
            && error.contains("expected: `Holds(down(k) < 2)`")
            && error.contains("`true` and `down(k) < 2` differ")
            && !error.contains("certifier refusal"),
        "expected the elaborator to refuse the claim, got: {error}"
    );
}

/// A case of a `let` bound to a call is the call's, and reaches a guard over the `let`: the guard stands for `p(g(y))`, which is `p(Option/some(w))` in the arm that takes `g(y)` for `some(w)`, in both checkers. A claim of the guard at another value is refused by the elaborator.
#[test]
fn a_case_of_a_let_bound_to_a_call_reaches_a_guard_over_it() {
    let program = |claimed: &str| {
        fill!(
            r#"
            use /std/{Bool, Nat, Option}
            use /std/Bool/{Holds, True}
            let at(g: (Nat) -> Option(Nat), p: (Option(Nat)) -> Bool, y: Nat) -> Nat =>
                let t = g(y);
                match p(t)
                | false => 0
                | true =>
                    match t
                    | none() => 0
                    | some(w) => let _p: Holds(p(${claimed})) = True/qed(); 1
                    end
                end;
            /std/print(Nat/to_str(at((n) => Option/some(n), (_) => true, 3)))
            "#,
            claimed
        )
    };

    for claimed in ["t", "Option/some(w)"] {
        assert_eq!(run(&program(claimed)), b"1", "{claimed}");
    }
    let error = error(&program("Option/some(w + 1)"));
    assert!(
        error.contains("type mismatch") && !error.contains("certifier refusal"),
        "expected the elaborator to refuse the claim, got: {error}"
    );
}

// A search for a bound reads what the scope holds, and settles nothing of it: under two matches on one call, an equation a `let` names is what it was once a bound stated after it is proved.
#[test]
fn an_equation_a_let_names_is_the_same_once_a_bound_is_searched_for_after_it() {
    let named = "let q: Eq()(g(x), m + 1) = Eq/refl();";
    let bound = "let _: Holds(m < m + 1) = prove();";
    for (first, second) in [(named, bound), (bound, named)] {
        let source = fill!(
            r#"
            use /std/{Nat, Eq, prove}
            use /std/Bool/{Holds}
            let same(a: Nat, b: Nat, e: Eq()(a, b)) -> Nat => 1;
            let f(g: (Nat) -> Nat, x: Nat) -> Nat =>
                match g(x)
                | 0 => 0
                | _ + 1 =>
                    match g(x)
                    | 0 => 0
                    | m + 1 =>
                        ${first}
                        ${second}
                        same(g(x), m + 1, q)
                    end
                end;
            /std/print(Nat/to_str(f((n) => n, 3)))
            "#,
            first,
            second
        );
        assert_eq!(run(&source), b"1", "{first}");
    }
}
