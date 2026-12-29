//! An arm is erased under what it was elaborated under: a case split under its scrutinee's refinement, an expression scrutinee as well as a variable. Erasure reads the type of each head it eliminates off the finished term and judges nothing, so a proof an arm passes is erased by its sort whatever is in scope, and what the refinement decides is a type's head: a case split's arm calls what has a function type only at the scrutinee's case, and is read with the scrutinee standing for that case.

use {crate::test_support::*, curios_common::fill};

// `g` is typed at `Step(x)`, a function type at a successor and at nothing else, so the call is read with `x` standing for `xp + 1`: with nothing refined, erasure meets a stuck `match` where it needs the callee's telescope.
#[test]
fn a_nat_case_split_is_erased_under_its_successor() {
    let source = r#"
        use /std/{Nat}
        def Step(n: Nat) -> Type =>
            match n | 0 => Nat | k + 1 => (Nat) -> Nat end;
        def f(x: Nat, g: Step(x), m: Nat) -> Nat =>
            match x | 0 => m | xp + 1 => g(m) + xp end;
        /std/print(Nat/to_str(f(5, (k) => k + 5, 4)))
        "#;
    assert_eq!(run(source), b"13");
}

// Both at once: a case split over an expression, whose predecessor is computed from the erased operand rather than re-derived from the expression. The equation is recorded under `count(x)` as written, which is how the callee's type spells it.
#[test]
fn a_nat_case_split_over_an_expression_is_erased_under_its_successor() {
    let source = r#"
        use /std/{Nat}
        def Step(n: Nat) -> Type =>
            match n | 0 => Nat | k + 1 => (Nat) -> Nat end;
        def count(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => count(k) + 1 end;
        def f(x: Nat, g: Step(count(x)), m: Nat) -> Nat =>
            match count(x) | 0 => m | xp + 1 => g(m) + xp end;
        /std/print(Nat/to_str(f(5, (k) => k + 5, 4)))
        "#;
    assert_eq!(run(source), b"13");
}

// A sequence case split binds its element and suffix as values the peel fills, and the arm is erased with the scrutinee standing for their cons: `Shape(l)` is a function type only there.
#[test]
fn a_list_case_split_is_erased_under_its_cons() {
    let source = r#"
        use /std/{Nat, List}
        def Shape(l: List(Nat)) -> Type =>
            match l | [] => Nat | [_, ..t] => (Nat) -> Nat end;
        def f(l: List(Nat), g: Shape(l)) -> Nat =>
            match l | [] => 0 | [_, ..t] => g(List/length(t)) end;
        /std/print(Nat/to_str(f([1, 2, 3], (k) => k + 1)))
        "#;
    assert_eq!(run(source), b"3");
}

// The packed carrier takes the same path as `List`, through its own cons value.
#[test]
fn a_bytes_case_split_is_erased_under_its_cons() {
    let source = r#"
        use /std/{Nat, Bytes}
        def Shape(b: Bytes) -> Type =>
            match b | 0x[] => Nat | 0x[_, ..t] => (Nat) -> Nat end;
        def f(b: Bytes, g: Shape(b)) -> Nat =>
            match b | 0x[] => 0 | 0x[_, ..t] => g(Bytes/length(t)) end;
        /std/print(Nat/to_str(f(0x[1, 2, 3], (k) => k + 1)))
        "#;
    assert_eq!(run(source), b"3");
}

// Past a dispatch's keys a value is none of them, which is what settles its type there, so the last arm takes it apart: matched, read a field of and called, at each carrier a dispatch has.
#[test]
fn a_dispatchs_last_arm_is_erased_past_its_keys() {
    for (carrier, key, other) in [("Nat", "5", "7"), ("Int", "+5", "-7"), ("Byte", "5", "7")] {
        for (shape, value, taken) in [
            ("{Nat, Nat}", "(1, 2)", "match x | (a, b) => a + b end"),
            ("{Nat, Nat}", "(1, 2)", "x.0 + x.1"),
            ("(Nat) -> Nat", "(k) => k + 1", "x(2)"),
            (
                "Option(Nat)",
                "Option/some(3)",
                "match x | some(a) => a | none() => 0 end",
            ),
        ] {
            let source = fill!(
                r#"
                use /std/{Nat, Int, Byte, Option}
                def At(n: ${carrier}) -> Type => match n | ${key} => Nat | _ => ${shape} end;
                def f(n: ${carrier}, x: At(n)) -> Nat => match n | ${key} => 0 | _ => ${taken} end;
                /std/print(Nat/to_str(f(${other}, ${value})))
                "#,
                carrier,
                key,
                shape,
                taken,
                other,
                value
            );
            assert_eq!(run(&source), b"3", "{carrier}, {taken}");
        }
    }
}

// An arm at a case its scrutinee is already settled against is no part of what elaboration hands on, the match being the arm of the scrutinee's value, so erasure reads nothing in it: the second match on one value, and the mixed arms of a pair of it, at each carrier a match splits. Each reads `x` as the arm around it does, and calls `gone`, which the program handed on states and names nowhere else.
#[test]
fn an_arm_no_value_takes_is_erased_as_one_nothing_reaches() {
    for (carrier, one, other, value) in [
        ("Bool", "true", "false", "true"),
        ("Nat", "0", "_ + 1", "0"),
        ("List(Nat)", "[]", "[_, .._]", "[]"),
        ("Side", "left()", "right()", "Side/left()"),
    ] {
        let source = |body: &str| {
            fill!(
                r#"
                use /std/{Bool, Nat, List, Option}
                induct Side: pub Type | left() | right() end
                def At(b: ${carrier}) -> Type => match b | ${one} => Option(Nat) | ${other} => {Nat, Nat} end;
                def gone(n: Nat) -> Nat => n;
                def f(b: ${carrier}, x: At(b)) -> Nat => ${body};
                /std/print(Nat/to_str(f(${value}, Option/some(3))))
                "#,
                carrier,
                one,
                other,
                body,
                value
            )
        };
        let (option, pair) = (
            "match x | some(a) => a | none() => 0 end",
            "match x | (a, c) => a + c end",
        );
        let twice = fill!(
            "match b | ${one} => match b | ${one} => ${option} | ${other} => gone(${option}) end | ${other} => 2 end",
            one,
            other,
            option
        );
        let paired = fill!(
            "match (b, b) | (${one}, ${one}) => ${option} | (${other}, ${other}) => ${pair} | (${one}, ${other}) => gone(${option}) | (${other}, ${one}) => gone(${pair}) end",
            one,
            other,
            option,
            pair
        );
        for body in [twice, paired] {
            let source = source(&body);
            assert_eq!(run(&source), b"3", "{carrier}: {body}");
            let handed = core_elab(&source);
            assert_eq!(handed.matches("/gone").count(), 1, "{handed}");
        }
    }
}

/// `F(either(b, e))` is a function type where `either` is `true` and `Nat` where it is not. A row `(_, false)` is copied to the leaf where `either(b, e)` is `false`, and there its arm `b = true` is one no value reaches: `either(true, e)` is `true`, so `x` is a `Nat` in it and `x(1)` is no call. The certifier refuses that arm and withdraws the refusal.
const A_WITHDRAWN_ARM: &str = r#"
use /std/{Nat, Bool}
def F(c: Bool) -> Type =>
    match c | true => (Nat) -> Nat | false => Nat end;
def either(b: Bool, e: Bool) -> Bool =>
    match b | true => true | false => e end;
"#;

/// Erasure reads nothing of an arm the certifier withdrew: in a definition, and in the term a program closes with, which no record files.
#[test]
fn an_arm_the_certifier_withdrew_is_not_erased() {
    for rest in [
        r#"
        def f(b: Bool, e: Bool, d: Bool, x: F(either(b, e))) -> Nat =>
            match (either(b, e), d)
            | (false, true) => 0
            | (_, false) => match b | true => x(1) | false => 2 end
            | (true, true) => 3
            end;
        /std/print(Nat/to_str(f(true, true, false, (k) => k + 5)))
        "#,
        r#"
        def run(g: (b: Bool, e: Bool, d: Bool, x: F(either(b, e))) -> Nat) -> Nat =>
            g(true, true, false, (k) => k + 5);
        /std/print(Nat/to_str(run((b, e, d, x) =>
            match (either(b, e), d)
            | (false, true) => 0
            | (_, false) => match b | true => x(1) | false => 2 end
            | (true, true) => 3
            end)))
        "#,
    ] {
        let source = fill!("${A_WITHDRAWN_ARM}${rest}", A_WITHDRAWN_ARM, rest);
        assert_eq!(run(&source), b"6", "{rest}");
    }
}

/// A payload whose type has no sort where no value comes is given no shape and stored nowhere: in the innermost arm `n` is `0`, so `g(0)` is both `true` and `false` and `D` a `Nat`, where the arm `pack(_)` binds a value of it. The arm that binds no payload is the control.
#[test]
fn a_payload_whose_type_has_no_sort_where_no_run_comes_is_erased() {
    for arm in ["pack(_)", "_"] {
        let source = fill!(
            r#"
            use /std/{Nat, Bool}
            induct Pack(T: Type): Type | pack(T) end
            def Sorted(b: Bool) -> Type => match b | true => Type | false => Nat end;
            def take(@A: Type, a: A) -> Nat => 1;
            def read(g: (Nat) -> Bool, n: Nat, D: Sorted(g(n))) -> Nat =>
                match g(n)
                | true =>
                    let used(mk: (Nat) -> Pack(D)) -> Nat =>
                        match g(0)
                        | true => 1
                        | false => match n | 0 => match mk(0) | ${arm} => 3 end | _ + 1 => 2 end
                        end;
                    take(used)
                | false => 0
                end;
            /std/print(Nat/to_str(read((_) => true, 0, Nat)))
            "#,
            arm
        );
        assert_eq!(run(&source), b"1", "{arm}");
    }
}

/// The same in a member of a recursive group, which is judged as one item, with a match values do reach in the withdrawn arm's sibling: it is asked as every arm of the group is, and each of its arms is erased.
#[test]
fn a_live_match_beside_a_withdrawn_arm_of_a_group_is_erased() {
    for (call, printed) in [
        ("f(2, true, true, false, (k) => k + 5)", b"6"),
        ("f(2, false, true, false, (k) => k + 5)", b"2"),
        ("f(2, false, false, false, 7)", b"4"),
    ] {
        let source = fill!(
            r#"${A_WITHDRAWN_ARM}
            def f(n: Nat, b: Bool, e: Bool, d: Bool, x: F(either(b, e))) -> Nat =>
                match n
                | 0 =>
                    match (either(b, e), d)
                    | (false, true) => 0
                    | (_, false) =>
                        match b
                        | true => x(1)
                        | false => match e | true => 2 | false => 4 end
                        end
                    | (true, true) => 3
                    end
                | m + 1 => g(m, b, e, d, x)
                end;
            def g(n: Nat, b: Bool, e: Bool, d: Bool, x: F(either(b, e))) -> Nat =>
                match n | 0 => 9 | m + 1 => f(m, b, e, d, x) end;
            /std/print(Nat/to_str(${call}))
            "#,
            A_WITHDRAWN_ARM,
            call
        );
        assert_eq!(run(&source), printed, "{call}");
    }
}

// A match on an equation is a function of its right side applied where it stands, `((X, d) => match d | refl() => Nat end)(g(n), e)`, and its arm answers a type because the case makes the parameter `X` be `Type`: read as its argument, `g(n)`, the arm would be walked for a value, and a type holds none. `under` answers a function whose body is such an arm, and `typed` reads a parameter at the type its case gives it.
#[test]
fn an_arm_that_makes_a_call_a_type_is_erased_as_one() {
    let source = r#"
        use /std/{Nat, Eq, Option}

        def plain(g: (Nat) -> Type, n: Nat, e: Eq()(Type, g(n))) -> g(n) => match e | refl() => Nat end;
        def under(g: (Nat) -> Type, n: Nat, e: Eq()(Type, g(n))) -> (Nat) -> g(n) =>
            (_) => match e | refl() => Nat end;
        def typed(g: (Nat) -> Type, n: Nat, e: Eq()(Option(Nat), g(n))) -> g(n) =>
            match e | refl() => Option/some(7) end;

        def read(k: (Type) -> Nat, A: Type) -> Nat => k(A);

        let first = read((_) => 1, plain((_) => Type, 0, Eq/refl()));
        let second = read((_) => 2, under((_) => Type, 0, Eq/refl())(3));
        let third = match typed((_) => Option(Nat), 0, Eq/refl()) | some(k) => k | none() => 0 end;
        /std/print(Nat/to_str(first * 100 + second * 10 + third))
        "#;

    assert_eq!(run(source), b"127");
}
