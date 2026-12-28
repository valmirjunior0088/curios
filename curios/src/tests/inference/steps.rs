//! Two calls of one head met as the two sides of a pair are unfolded: what their arguments agree on is what the implicit is, where the types an argument states and its parameter states spell one call at some step.
//!
//! What a step gives is one answer among several, taken where the call has read its arguments and by the comparison any pair is asked by, so each program that compiles is run: the certifier has then judged what the elaborator admitted, and the text printed is the answer taken.

use {crate::test_support::*, curios_common::fill};

/// `body` over the names these programs share, its last line the text printed.
fn program(body: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool, List, Eq, print}
        use /std/Bool/{Holds, True}
        ${body}
        "#,
        body
    )
}

// `x < 64` is a call of `Nat`'s method, and its rule takes a successor off both sides: `x <= 63`, against `x + 1 <= ?b`, says nothing of `?b`. The two calls of the method do.
#[test]
fn an_implicit_is_what_two_calls_of_a_method_give_it_before_a_rule_rewrites_them() {
    let source = program(
        r#"
        def bound(a: Nat, @b: Nat, p: Holds(a < b)) -> Nat => b;
        def used(x: Nat, p: Holds(x < 64)) -> Nat => bound(x, p);
        print(Nat/to_str(used(3, True/qed())))
        "#,
    );

    assert_eq!(run(&source), b"64");
}

/// `gate`, whose body is a match that waits, so that nothing below its call says what its arguments are, and `pick`, whose call becomes `gate`'s one step down though its own body names no definition. `call` is what the program prints.
fn brought_in(call: &str) -> String {
    program(&fill!(
        r#"
        def gate(n: Nat, m: Nat, c: Bool) -> Bool => match c | true => n < m | false => false end;
        def pick(f: (Nat, Nat, Bool) -> Bool, n: Nat, m: Nat, c: Bool) -> Bool => f(n, m, c);
        def least(@a: Nat, @b: Nat, @c: Bool, p: Holds(gate(a, b, c))) -> Nat => b;
        def given(x: Nat, c: Bool, p: Holds(pick(gate, x, 64, c))) -> Nat => ${call};
        print(Nat/to_str(given(3, true, True/qed())))
        "#,
        call
    ))
}

// The head the two calls share is one an argument brings in, so no reading of which definition names which would stop at it.
#[test]
fn a_head_an_argument_brings_in_is_met_like_any_other() {
    assert_eq!(run(&brought_in("least(p)")), b"64");
    assert_eq!(run(&brought_in("least(@x, @64, @c, p)")), b"64");
}

// Two calls agree on what a lambda's parameter is open in, and are asked before the lambda is read: `e` proves `true` is `false`, which its empty match has to know.
#[test]
fn what_two_calls_agree_on_is_taken_before_a_lambda_reads_it() {
    let source = program(
        r#"
        def both(x: Bool, y: Bool) -> Bool => match y | true => x | false => false end;
        def lemma(@a: Bool, @b: Bool, prefix: Holds(both(a, b)), piece: (Eq()(a, false)) -> Holds(b)) -> Bool => a;
        def used(y: Bool, p: Holds(both(true, y))) -> Bool => lemma(p, (e) => match e end);
        print(Bool/to_str(used(true, True/qed())))
        "#,
    );

    assert_eq!(run(&source), b"true");
}

// A pair one part of which agrees while another waits gives what agreed: `poly`'s call says what `a` is, the lambda is read at a type that decides, and its body gives the part that waited.
#[test]
fn a_part_that_agrees_is_taken_while_another_waits() {
    let source = program(
        r#"
        def poly(n: Nat) -> Nat => n * n + n;
        def Read(n: Nat) -> Type => match n | 0 => Nat | _ + 1 => {Nat, Bool} end;
        struct Two(n: Nat, m: Nat): Type { size: Nat }
        def Both(n: Nat, m: Nat) -> Type => Two(poly(n), m);
        def both(@a: Nat, @b: Nat, @d: Nat, p: Both(a, b + 1 + d), k: (Read(a)) -> List/Sized(Nat, b)) -> Nat => b;
        def used(x: Nat, y: Nat, z: Nat, p: Both(x + 1, y + z + 1), k: (Nat) -> List/Sized(Nat, y)) -> Nat =>
            both(p, (v) => k(v.0));
        print(Nat/to_str(used(1, 0, 5, Two { size = 1 }, (_) => List/Sized/nil())))
        "#,
    );

    assert_eq!(run(&source), b"0");
}

// A pair that says nothing while a part of it is unknown is asked again once the part is: `gate` is a comparison only where `c` is `true`, which the lambda's body says, and only then is `b` the `64` the argument's type is written with.
#[test]
fn a_pair_that_said_nothing_is_asked_again_once_a_part_of_it_is_known() {
    let source = program(
        r#"
        induct Flag: (Bool) -> Type | flag(c: Bool): (c) end
        def gate(n: Nat, m: Nat, c: Bool) -> Bool => match c | true => n < m | false => false end;
        def least(@a: Nat, @b: Nat, @c: Bool, p: Holds(gate(a, b, c)), q: (List/Sized(Nat, a)) -> Flag(c)) -> Nat => b;
        def used(x: Nat, p: Holds(x < 64)) -> Nat => least(p, (_) => Flag/flag(true));
        print(Nat/to_str(used(3, True/qed())))
        "#,
    );

    assert_eq!(run(&source), b"64");
}

/// `lemma`'s implicit `k` stands in a call under a match whose arm alone says `x` is of the unit type, beside an argument that calls the same at `u`. `call` is how the two reach `g`, which hands its last argument on where no type reaches it, and `lemma` is declared with `parameters` and called with `arguments`.
fn at_the_unit_type(call: &str, parameters: &str, arguments: &str) -> String {
    program(&fill!(
        r#"
        use /std/{Option}
        def Sel(A: Type, maybe: Option(Nat)) -> Type => match maybe | some(_) => A | none() => Nat end;
        def g(k: ({{}, Nat}) -> Nat, c: Bool, u: {}) -> Nat => k(match c | true => (u, 1) | false => (u, 2) end);
        struct Held: Type { call: (({{}, Nat}) -> Nat, Bool, {}) -> Nat }
        def held: Held = Held { call = g };
        induct At: (Nat) -> Type | at(n: Nat): (n) end
        induct Same: (({{}, Nat}) -> Nat) -> Type | same(k: ({{}, Nat}) -> Nat): (k) end
        def used(
            h: ({{}, Nat}) -> Nat, c: Bool, maybe: Option(Nat), u: {}, x: Sel({}, maybe), q: Same(h),
            lemma: (@k: ({{}, Nat}) -> Nat, ${parameters}p: At(match maybe | some(_) => ${call}(k, c, x) | none() => 0 end)) -> Nat,
            p: At(match maybe | some(_) => ${call}(h, c, u) | none() => 0 end),
        ) -> Nat => lemma(${arguments});
        print("ok")
        "#,
        call,
        parameters,
        arguments
    ))
}

// What the arguments of two calls solve is never what decides the pair. The calls agree at `k := h`, `x` being a unit there, and `g` called by its name is held one by its arguments whether `k` is learned from the pair, given by another argument or written; reached through a field the two are unfolded, by the certifier as here, and are apart whichever way `k` is given.
#[test]
fn a_pair_two_calls_agree_on_is_decided_as_any_pair_is() {
    for (parameters, arguments) in [("", "p"), ("", "@h, p"), ("q: Same(k), ", "q, p")] {
        assert_eq!(run(&at_the_unit_type("g", parameters, arguments)), b"ok");
        error(&at_the_unit_type("held.call", parameters, arguments));
    }
}

// Where no two calls the pair is spelled with agree whole, what a part of it solves is taken though the rest waits: `through(?f, e)` says what `f` is, and `?f(e)`, which says nothing until it is known, then holds. The two parts are the indices of one family.
#[test]
fn what_a_part_solves_is_taken_where_nothing_agrees_whole() {
    let source = program(
        r#"
        induct Is: (Bool) -> Type | is(e: Bool): (e) end
        induct Both: (Bool, Bool) -> Type | both(e: Bool, f: Bool): (e, f) end
        def through(f: (Bool) -> Bool, e: Bool) -> Bool => f(f(e));
        def lemma(@e: Bool, @f: (Bool) -> Bool, p: Both(f(e), through(f, e)), q: Is(e)) -> Bool => f(e);
        def used(
            g: (Bool) -> Bool, c: Bool, d: Bool,
            p: Both(g(g(c && d)), through((e: Bool) => g(g(e)), c && d)),
            q: Is(c && d),
        ) -> Bool => lemma(p, q);
        print(Bool/to_str(used((e) => e, true, true, Both/both(true, true), Is/is(true))))
        "#,
    );

    assert_eq!(run(&source), b"true");
}

// Steps end at a recursive member's call: `run(3, 0)` passes through `run(1, 2)`, a state of the run nobody wrote, and `?n` is not `1`.
#[test]
fn a_recursions_run_gives_no_implicit_a_state_it_passes_through() {
    let used = |call: &str| {
        program(&fill!(
            r#"
            def run(n: Nat, acc: Nat) -> Nat => match n | 0 => acc | p + 1 => run(p, acc + 1) end;
            def at(@n: Nat, e: Eq()(run(n, 2), run(n, 2))) -> Nat => n;
            def used(e: Eq()(run(3, 0), run(3, 0))) -> Nat => ${call};
            print(Nat/to_str(used(Eq/refl())))
            "#,
            call
        ))
    };

    error(&used("at(e)"));
    assert_eq!(run(&used("at(@1, e)")), b"1");
}

/// A function whose implicits `x` and `y` stand under `pattern`, handed a list of `actual` elements where `a` and `b` are declared as `declared` declares them. What it answers is read once the call has completed, as a list of `size` elements.
fn under(pattern: &str, actual: &str, declared: &str, size: &str) -> String {
    program(&fill!(
        r#"
        def area(n: Nat, m: Nat) -> Nat => n * m;
        def used(${declared}, g: (@x: Nat, @y: Nat, v: List/Sized(Nat, ${pattern})) -> List/Sized(Nat, x), w: List/Sized(Nat, ${actual})) -> List/Sized(Nat, ${size}) =>
            let r = g(w);
            r;
        print("ok")
        "#,
        pattern,
        actual,
        declared,
        size
    ))
}

// A call is read as it is written, whatever its operation commutes: `*` and `+` are calls of a method, and give what a definition of the program's own gives, under either order of declaration.
#[test]
fn a_call_of_a_commutative_operation_gives_its_arguments_as_they_are_written() {
    for (pattern, actual) in [
        ("x * y", "a * b"),
        ("x + y", "a + b"),
        ("area(x, y)", "area(a, b)"),
    ] {
        for declared in ["a: Nat, b: Nat", "b: Nat, a: Nat"] {
            assert_eq!(run(&under(pattern, actual, declared, "a")), b"ok");
            error(&under(pattern, actual, declared, "b"));
        }
    }
}

// `==` says the same of its two sides whichever is written first, and its call is read as it is written all the same.
#[test]
fn a_call_of_an_equality_gives_its_sides_as_they_are_written() {
    for (declared, given) in [("x: Nat, y: Nat", "7, 7"), ("y: Nat, x: Nat", "7, 7")] {
        let source = |size: &str| {
            program(&fill!(
                r#"
                def same(@a: Nat, @b: Nat, p: Holds(a == b)) -> List/Sized(Nat, a) => List/Sized/replicate(a, 0);
                def used(${declared}, p: Holds(x == y)) -> List/Sized(Nat, ${size}) =>
                    let r = same(p);
                    r;
                let _ = used(${given}, True/qed());
                print("ok")
                "#,
                declared,
                size,
                given
            ))
        };

        assert_eq!(run(&source("x")), b"ok");
        error(&source("y"));
    }
}

/// Lemmas whose sides are implicit, over a comparison of `number`s.
fn lemmas(number: &str, body: &str) -> String {
    program(&fill!(
        r#"
        use /std/{Int, Str}
        def less(@a: ${number}, @b: ${number}, p: Holds(a < b)) -> ${number} => b;
        def low(@a: ${number}, @b: ${number}, p: Holds(a <= b)) -> ${number} => a;
        ${body}
        "#,
        number,
        body
    ))
}

// A bound that is a literal, a successor or a name gives the implicit alike: the two calls of `<` say what its sides are, where its rule would have said `63` of `64` and nothing of the other.
#[test]
fn both_sides_of_a_comparison_are_given_whatever_the_bound_is() {
    let source = lemmas(
        "Nat",
        r#"
        def literal(x: Nat, p: Holds(x < 64)) -> Nat => less(p);
        def successor(x: Nat, y: Nat, p: Holds(x < y + 1)) -> Nat => less(p);
        def named(x: Nat, y: Nat, p: Holds(x < y)) -> Nat => less(p);
        print(Str/join([Nat/to_str(literal(1, True/qed())), Nat/to_str(successor(1, 6, True/qed())), Nat/to_str(named(1, 5, True/qed()))], " "))
        "#,
    );
    assert_eq!(run(&source), b"64 7 5");

    let source = lemmas(
        "Int",
        r#"
        def literal(x: Int, p: Holds(x < +64)) -> Int => less(p);
        def successor(x: Int, y: Int, p: Holds(x < y + +1)) -> Int => less(p);
        print(Str/join([Int/to_str(literal(+1, True/qed())), Int/to_str(successor(+1, +6, True/qed()))], " "))
        "#,
    );
    assert_eq!(run(&source), b"+64 +7");
}

// The call the two types share is under a definition of the program's own, which no first step of either spells.
#[test]
fn a_comparison_under_a_definition_gives_its_sides() {
    let source = lemmas(
        "Nat",
        r#"
        def small(n: Nat) -> Bool => n < 64;
        def used(x: Nat, p: Holds(small(x))) -> Nat => less(p);
        print(Nat/to_str(used(1, True/qed())))
        "#,
    );

    assert_eq!(run(&source), b"64");
}

// `x < 64` is `x + 1 <= 64`, and is handed to a lemma over `<=` as that, whether its bound is a literal, whose successor a rule takes off, or a name.
#[test]
fn an_implicit_does_not_follow_whether_a_bound_is_a_literal() {
    let source = lemmas(
        "Nat",
        r#"
        def literal(x: Nat, p: Holds(x < 64)) -> Nat => low(p);
        def named(x: Nat, y: Nat, p: Holds(x < y)) -> Nat => low(p);
        print(Str/join([Nat/to_str(literal(5, True/qed())), Nat/to_str(named(5, 64, True/qed()))], " "))
        "#,
    );

    assert_eq!(run(&source), b"6 6");
}

/// Transitivity through a middle that `p` states as `64` and `q` as `middle`.
fn through(middle: &str) -> String {
    program(&fill!(
        r#"
        def chained(x: Nat, c: Nat, p: Holds(x < 64), q: Holds(${middle} <= c)) -> Holds(x < c) => Nat/le/trans(p, q);
        print("ok")
        "#,
        middle
    ))
}

// Two proofs that state one middle are chained through it. Two that state two are refused though the second is the stronger, naming both: `63 <= c` is another fact than the one `x < 64` is chained to.
#[test]
fn two_proofs_are_chained_through_the_middle_both_state() {
    assert_eq!(run(&through("64")), b"ok");

    let report = error(&through("63"));
    assert!(
        report.contains("one: `64`") && report.contains("another: `63`"),
        "{report}"
    );
}

// What an operation's operands would solve waits for the arguments still to be read, so a lemma takes them in either order: `x <= 63` is `x + 1 <= 64`, which the other two state.
#[test]
fn an_operands_answer_is_not_taken_ahead_of_an_argument_that_states_it() {
    for (parameters, arguments) in [
        (
            "p: Holds(a <= b), u: List/Sized(Nat, a), v: List/Sized(Nat, b)",
            "p, u, v",
        ),
        (
            "u: List/Sized(Nat, a), v: List/Sized(Nat, b), p: Holds(a <= b)",
            "u, v, p",
        ),
    ] {
        let source = program(&fill!(
            r#"
            def lemma(@a: Nat, @b: Nat, ${parameters}) -> Nat => b;
            def used(x: Nat, p: Holds(x <= 63), u: List/Sized(Nat, x + 1), v: List/Sized(Nat, 64)) -> Nat => lemma(${arguments});
            print("ok")
            "#,
            parameters,
            arguments
        ));

        assert_eq!(run(&source), b"ok", "{arguments}");
    }
}

// What a module's calls are solved to does not follow the order its declarations are written in.
#[test]
fn a_module_written_in_another_order_is_solved_alike() {
    let mut declarations = [
        "def less(@a: Nat, @b: Nat, p: Holds(a < b)) -> Nat => b;",
        "def small(n: Nat) -> Bool => n < 64;",
        "def used(x: Nat, p: Holds(small(x))) -> Nat => less(p);",
        "def chained(x: Nat, c: Nat, p: Holds(x < 64), q: Holds(64 <= c)) -> Holds(x < c) => Nat/le/trans(p, q);",
    ];
    for _ in 0..declarations.len() {
        declarations.rotate_left(1);
        let source = program(&format!(
            "{}\nprint(Nat/to_str(used(1, True/qed())))",
            declarations.join("\n")
        ));

        assert_eq!(run(&source), b"64");
    }
}

// Where one list ends and the next begins is no more an operand's to say: `[..xs, ..ys]` against `[..?s, ..?t]` waits for the argument that states `s`. A generator each opens with has one answer, and is taken where the two meet.
#[test]
fn where_a_list_is_parted_is_not_taken_ahead_of_an_argument_that_states_it() {
    let source = program(
        r#"
        induct At: (List(Nat)) -> Type | at(xs: List(Nat)): (xs) end
        def parted(@s: List(Nat), @t: List(Nat), p: At([..s, ..t]), q: At(s)) -> List(Nat) => t;
        def opened(@h: Nat, @t: List(Nat), p: At([h, ..t]), q: (e: Eq()(h, h)) -> At(t)) -> Nat => h;
        def used(xs: List(Nat), ys: List(Nat), p: At([..xs, ..ys]), q: At([])) -> List(Nat) => parted(p, q);
        def first(x: Nat, xs: List(Nat), p: At([x, ..xs])) -> Nat => opened(p, (_) => At/at(xs));
        let given = used([1], [2, 3], At/at([1, 2, 3]), At/at([]));
        print(Nat/to_str(List/length(given) * 10 + first(7, [8], At/at([7, 8]))))
        "#,
    );

    assert_eq!(run(&source), b"37");
}

// An implicit function met at an application is one function among those that come to it: `through(?f, ?a)` unfolded is `?f(?f(?a))`, and matched head by head against `g(g(g(g(c))))` it would give `g(g(c))` for `a`, which another argument states is `c`. The match waits for that argument wherever it stands, and is taken where nothing else says.
#[test]
fn an_implicit_function_is_not_matched_ahead_of_an_argument_that_states_its_own() {
    let source = |parameters: &str, arguments: &str| {
        program(&fill!(
            r#"
            induct Is: (Bool) -> Type | is(e: Bool): (e) end
            def through(f: (Bool) -> Bool, e: Bool) -> Bool => f(f(e));
            def used(
                g: (Bool) -> Bool, c: Bool, d: Bool,
                p: Holds(c == d), t: Is(through((e: Bool) => g(g(e)), c)), q: Is(c), h: Is(g(c)),
                lemma: (@a: Bool, @f: (Bool) -> Bool, ${parameters}) -> Is(a),
            ) -> Is(c) => lemma(${arguments});
            print("ok")
            "#,
            parameters,
            arguments
        ))
    };

    for (parameters, arguments) in [
        (
            "@b: Bool, p: Holds(a == b), t: Is(through(f, a)), q: Is(a)",
            "p, t, q",
        ),
        (
            "@b: Bool, t: Is(through(f, a)), p: Holds(a == b), q: Is(a)",
            "t, p, q",
        ),
        ("t: Is(through(f, a)), q: Is(a)", "t, q"),
        ("h: Is(f(a))", "h"),
    ] {
        assert_eq!(run(&source(parameters, arguments)), b"ok", "{arguments}");
    }
}

// An answer nothing in the program states is no part of an agreement, though it stands inside an argument of two calls that otherwise agree: `Both(?n, ?F(?A))` against `Both(2, List(Nat))` says what `n` is, and `?F` is `List` only by a guess. The lambda beside it is read first, and states the function.
#[test]
fn a_function_guessed_inside_two_calls_is_taken_after_a_lambda_that_states_it() {
    let source = |parameter: &str, argument: &str| {
        program(&fill!(
            r#"
            induct Is: (Nat) -> Type | is(n: Nat): (n) end
            induct Of: ((Type) -> Type) -> Type | of(F: (Type) -> Type): (F) end
            struct Two(n: Nat, A: Type): Type { size: Nat }
            def poly(n: Nat) -> Nat => n * n + n;
            def Both(n: Nat, A: Type) -> Type => Two(poly(n), A);
            def lemma(@n: Nat, @F: (Type) -> Type, @A: Type, p: Both(n, F(A)), k: ({Nat, A}) -> ${parameter}, a: A) -> Is(n) => Is/is(n);
            def used(p: Both(2, List(Nat))) -> Is(2) => lemma(p, ${argument}, 3);
            print("ok")
            "#,
            parameter,
            argument
        ))
    };

    // `F` answers `List(Nat)` of anything, which the guess would not have found.
    assert_eq!(
        run(&source("Of(F)", "(v) => Of/of((X: Type) => List(Nat))")),
        b"ok"
    );
    // Where nothing states it, it is `List`.
    assert_eq!(run(&source("Nat", "(v) => v.0")), b"ok");
}

// An operand that says nothing until the one beside it is read is asked again once it has been, so a lemma may write the two either way round. `through(?f, ?e)` says what `f` and `e` are, and `?f(?e)`, whose head is open, then holds.
#[test]
fn an_operand_that_waits_is_asked_again_after_the_one_beside_it() {
    for (carrier, call) in [
        ("Bool", "same(LEFT, RIGHT)"),
        ("Bool", "LEFT == RIGHT"),
        ("Bool", "LEFT != RIGHT"),
        ("Bool", "LEFT && RIGHT"),
        ("Bool", "LEFT || RIGHT"),
        ("Bool", "curried(LEFT)(RIGHT)"),
        ("Bool", "curried(RIGHT)(LEFT)"),
        ("Nat", "LEFT == RIGHT"),
        ("Nat", "LEFT < RIGHT"),
    ] {
        let stated = |[left, right]: [&str; 2]| call.replace("LEFT", left).replace("RIGHT", right);
        let source = |lemma: [&str; 2], used: [&str; 2]| {
            let (lemma, used) = (stated(lemma), stated(used));

            program(&fill!(
                r#"
                induct Is: (${carrier}) -> Type | is(e: ${carrier}): (e) end
                def through(f: (${carrier}) -> ${carrier}, e: ${carrier}) -> ${carrier} => f(f(e));
                def same(e: Bool, f: Bool) -> Bool => e == f;
                def curried(e: Bool) -> (Bool) -> Bool => (f) => e == f;
                def lemma(@e: ${carrier}, @f: (${carrier}) -> ${carrier}, p: Holds(${lemma}), q: Is(e)) -> ${carrier} => f(e);
                def used(g: (${carrier}) -> ${carrier}, c: ${carrier}, p: Holds(${used}), q: Is(c)) -> ${carrier} => lemma(p, q);
                print("ok")
                "#,
                carrier,
                lemma,
                used
            ))
        };
        let (waits, says) = ("f(e)", "through(f, e)");
        let (waits_here, says_here) = ("g(g(c))", "through((e) => g(g(e)), c)");

        for (lemma, used) in [
            ([waits, says], [waits_here, says_here]),
            ([says, waits], [says_here, waits_here]),
        ] {
            assert_eq!(
                run(&source(lemma, used)),
                b"ok",
                "{carrier}: {call}, {lemma:?}"
            );
        }
        error(&source([waits, says], ["g(c)", says_here]));
    }
}

/// What a guard's question refuses is no answer to the comparison it is asked in. Reducing `run(n, box(pick(n, c)))` asks whether it is the guard `run(n, box(c))`, with that guard's own equation withheld, and there `pick(n, c)` is not `c`; the next argument asks the same of the two where the equation stands, and it is.
#[test]
fn what_a_guards_question_refuses_is_asked_again_where_the_guard_holds() {
    for [stated, given] in [["pick(n, c)", "c"], ["c", "pick(n, c)"]] {
        let source = program(&fill!(
            r#"
            def through(f: (Bool) -> Bool, e: Bool) -> Bool => f(f(e));
            def run(n: Nat, b: Bool) -> Bool => match n | 0 => b | k + 1 => run(k, b) end;
            def box(b: Bool) -> Bool => b;
            def plain(b: Bool) -> Bool => b;
            def pick(n: Nat, c: Bool) -> Bool => match run(n, box(c)) | true => c | false => false end;
            def hush(_m: Nat, _w: Bool, _a: Bool, _d: Bool, b: Bool) -> Bool => b;
            def lemma(n: Nat, c: Bool, @m: Nat, @e: Bool, @f: (Bool) -> Bool, p: Holds(hush(m, f(e), plain(run(n, box(pick(n, c)))), ${stated}, through(f, e)))) -> Nat => m;
            def used(n: Nat, c: Bool, h: (Bool) -> Bool, d: Bool, p: Holds(hush(3, h(d), run(n, box(pick(n, c))), ${given}, through(h, d)))) -> Nat => match run(n, box(c)) | true => lemma(n, c, p) | false => 0 end;
            print("ok")
            "#,
            stated,
            given
        ));

        assert_eq!(run(&source), b"ok", "{stated} against {given}");
    }
}

/// Two premises that give one implicit two answers are told so whichever way round an operand that waits is written. `keep` takes no notice of its function, so either answer would do, and neither is the author's.
#[test]
fn two_answers_for_an_implicit_are_told_whichever_operand_waits() {
    for call in ["same(LEFT, RIGHT)", "same(RIGHT, LEFT)"] {
        let stated = |left: &str, right: &str| call.replace("LEFT", left).replace("RIGHT", right);
        let (lemma, used) = (stated("f(e)", "keep(f, e)"), stated("g(c)", "keep(g, c)"));
        let source = |second: &str| {
            program(&fill!(
                r#"
                def keep(_f: (Bool) -> Bool, e: Bool) -> Bool => e;
                def same(e: Bool, f: Bool) -> Bool => e == f;
                def lemma(@e: Bool, @f: (Bool) -> Bool, p: Holds(${lemma}), r: Holds(same(keep(f, e), e))) -> Bool => f(e);
                def used(g: (Bool) -> Bool, h: (Bool) -> Bool, c: Bool, p: Holds(${used}), r: Holds(same(keep(${second}, c), c))) -> Bool => lemma(p, r);
                print("ok")
                "#,
                lemma,
                used,
                second
            ))
        };

        assert!(error(&source("h")).contains("ambiguous argument"), "{call}");
        assert_eq!(run(&source("g")), b"ok", "{call}");
    }
}

/// Of two implicits a call leaves open, the one given two answers is named, whichever its function declares first. The other is `c` by both premises, and writing it would settle nothing.
#[test]
fn the_implicit_given_two_answers_is_the_one_named() {
    for (implicits, written) in [
        ("@e: Bool, @f: (Bool) -> Bool", "@c, @g, "),
        ("@f: (Bool) -> Bool, @e: Bool", "@g, @c, "),
    ] {
        let source = |given: &str| {
            program(&fill!(
                r#"
                def same(e: Bool, f: Bool) -> Bool => e == f;
                def keep(f: (Bool) -> Bool, e: Bool) -> Bool => e;
                def lemma(${implicits}, p: Holds(same(keep(f, e), f(e))), r: Holds(same(keep(f, e), e))) -> Bool => f(e);
                def used(g: (Bool) -> Bool, c: Bool, p: Holds(same(keep(g, c), g(c))), r: Holds(same(keep((_) => g(c), c), c))) -> Bool => lemma(${given}p, r);
                print("ok")
                "#,
                implicits,
                given
            ))
        };

        let report = error(&source(""));
        assert!(
            report.contains("two types each give the implicit argument `f` of `lemma` a value"),
            "{implicits}:\n{report}"
        );
        assert_eq!(run(&source(written)), b"ok", "{implicits}");
    }
}
