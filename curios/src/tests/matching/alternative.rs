//! An arm's alternatives: the arms they abbreviate, each typed under its own cases, matching no value in common and binding the same names.

use crate::test_support::*;

#[test]
fn an_arm_is_taken_by_a_value_any_of_its_alternatives_matches() {
    let source = r#"
        use /std/{Nat, print}
        induct Shape: Type
        | circle(Nat)
        | square(Nat)
        | point()
        end
        def size(s: Shape) -> Nat =>
            match s
            | circle(n) | square(n) => n
            | point() => 0
            end;
        def blank(c: Nat) -> Nat =>
            match c
            | ' ' | '\t' | '\n' => 1
            | _ => 0
            end;
        print(Nat/to_str(size(Shape/circle(3)) + size(Shape/square(4)) + size(Shape/point()) + blank(9) + blank(97)))
        "#;

    assert_eq!(run(source), b"8");
}

/// Each alternative binds its names where it writes them and at the types they have there: `x` is a `Nat` under `left` and a `Str` under `right`, and the body finds a witness for each.
#[test]
fn a_name_stands_where_each_alternative_writes_it_at_the_type_it_has_there() {
    let source = r#"
        use /std/{Nat, Str, Show, print}
        induct Either: Type
        | left(Nat)
        | right(Str, Nat)
        end
        def shown(e: Either) -> Str =>
            match e
            | left(x) | right(x, _) => Show/show(x)
            end;
        print(Str/concat(shown(Either/left(3)), shown(Either/right("hi", 4))))
        "#;

    assert_eq!(run(source), b"3hi");
}

/// The body is typed under each alternative's own case, so a proof that holds case by case is written once: `Eq/refl()` holds at `true` and at `false`, and not at a `b` neither case fixes.
#[test]
fn a_proof_that_holds_case_by_case_is_written_once_for_its_alternatives() {
    let proof = |body: &str| {
        format!(
            r#"
            use /std/{{Bool, Eq, print}}
            def flip(b: Bool) -> Bool => match b | true => false | false => true end;
            def twice(b: Bool) -> Eq()(flip(flip(b)), b) => {body};
            print("ok")
            "#
        )
    };

    assert_eq!(
        run(&proof("match b | true | false => Eq/refl() end")),
        b"ok"
    );
    let error = error(&proof("Eq/refl()"));
    assert!(error.contains("type mismatch"), "unexpected error: {error}");
}

/// An alternative that is a case of another adds nothing to the arm, in whichever order the two are written.
#[test]
fn an_alternative_that_is_a_case_of_another_is_refused() {
    for arm in ["some(0) | some(_)", "some(_) | some(0)"] {
        let source = format!(
            r#"
            use /std/{{Nat, Option, print}}
            def f(o: Option(Nat)) -> Nat => match o | {arm} => 1 | none() => 0 end;
            print(Nat/to_str(f(Option/none())))
            "#
        );

        let error = error(&source);
        assert!(
            error.contains("the alternative `some(0)` is a case of `some(_)` in the same arm"),
            "unexpected error for {arm}: {error}"
        );
    }
}

/// Two alternatives that meet would leave which typing a shared value takes to the order they are written in.
#[test]
fn alternatives_that_meet_are_refused_with_the_value_they_share() {
    let source = r#"
        use /std/{Nat, Bool, print}
        def f(p: {Bool, Bool}) -> Nat =>
            match p
            | (true, _) | (_, true) => 1
            | (false, false) => 0
            end;
        print(Nat/to_str(f((true, false))))
        "#;

    let error = error(source);
    assert!(
        error.contains("`(true, _)` and `(_, true)` both match `(true, true)`, in one arm"),
        "unexpected error: {error}"
    );
}

/// Against the arms beside it an alternative is held as an arm is: one a general arm before it covers is reached by no value.
#[test]
fn an_alternative_an_arm_before_it_covers_is_refused() {
    let source = r#"
        use /std/{Nat, Option, print}
        def f(o: Option(Nat)) -> Nat =>
            match o
            | some(_) => 1
            | some(0) | none() => 2
            end;
        print(Nat/to_str(f(Option/none())))
        "#;

    let error = error(source);
    assert!(
        error.contains(
            "no value reaches this arm past the arms before it\n│  `some(_)` is among them"
        ),
        "unexpected error: {error}"
    );
}

/// What one alternative's typing refuses is reported with the alternative, since the body alone does not say under which it failed.
#[test]
fn a_refusal_under_one_alternative_names_it() {
    let source = r#"
        use /std/{Nat, Str, print}
        induct Either: Type
        | left(Nat)
        | right(Str)
        end
        def next(e: Either) -> Nat =>
            match e
            | left(x) | right(x) => x + 1
            end;
        print(Nat/to_str(next(Either/left(3))))
        "#;

    let error = error(source);
    assert!(
        error.contains("under the alternative `right(x)`"),
        "unexpected error: {error}"
    );
}

/// A bound nothing proves is reported once its arm has closed, and is told by its place for which alternative it is left open: every one it stands under, since any of them may be the one it fails for. In an arm of one pattern it is told of none.
#[test]
fn a_bound_left_open_under_an_alternative_says_where_that_is_written() {
    let program = |definition: &str| {
        format!(
            "use /std/{{Nat}}\nuse /std/Bool/{{Holds}}\ndef needs(n: Nat, @_: Holds(0 < n)) -> Nat => n;\n{definition}\n/std/print(\"\")\n"
        )
    };
    let told = "it fails for the alternative written here";

    let lone = error(&program(
        "def f(n: Nat) -> Nat => match n | 0 | 1 => needs(n) | _ => 0 end;",
    ));
    assert!(lone.contains("undischarged bound"), "{lone}");
    assert!(lone.contains(&format!("{told}; 4:35")), "{lone}");
    assert_eq!(lone.matches(told).count(), 1, "{lone}");

    let nested = error(&program(
        "def g(n: Nat, m: Nat) -> Nat => match n | 0 | 1 => match m | 2 | 3 => needs(n) | _ => 1 end | _ => 0 end;",
    ));
    for place in ["4:43", "4:62"] {
        assert!(nested.contains(&format!("{told}; {place}")), "{nested}");
    }

    let single = error(&program(
        "def f(n: Nat) -> Nat => match n | 0 => needs(n) | _ => 0 end;",
    ));
    assert!(
        single.contains("undischarged bound") && !single.contains(told),
        "{single}"
    );
    // What rules the alternative out is told of it, now that the report says which it is.
    let ruled_out = error(&program(
        "induct C: pub Type | a() | b() | c() end\ndef at(v: C) -> Nat => match v | a() => 0 | b() => 1 | c() => 2 end;\ndef h(v: C) -> Nat => match at(v) == 1 | true => 0 | false => match v | a() => 1 | b() | c() => needs(0) end end;",
    ));
    assert!(
        ruled_out.contains("no value takes this alternative") && ruled_out.contains(told),
        "{ruled_out}"
    );
}
