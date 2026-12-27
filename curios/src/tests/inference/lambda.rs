//! A lambda whose type its term has yet to learn is checked where that term completes, at the type its annotations state.
//!
//! A lambda read at a type nothing has given waits for a function type, since only an expectation can supply a hidden binder. Where the term that awaits its type has read its parts none is coming, and the lambda is checked at the type its annotations and body state, one whose every domain is annotated ahead of one with a domain left open. So a lambda bound through a call has its type on the next line, a lambda beside it types it whichever is read first, and a numeral in its body that its domain reaches waits with the domain. Each program that compiles is run, so the certifier has judged what the elaborator admitted.

use {crate::test_support::*, curios_common::fill};

/// `body` over the declarations these programs share, its last line the text printed.
fn program(body: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Int, Byte, Bool, List, Str, Show, print}
        let id(@A: Type, a: A) -> A => a;
        let first(@A: Type, x: A, pin: A) -> A => x;
        let second(@A: Type, pin: A, x: A) -> A => x;
        let b: Byte = 7;
        let c: Bool = true;
        let and(s: Str, t: Str) -> Str => Str/concat(s, Str/concat(" ", t));
        ${body}
        "#,
        body
    )
}

// The call is read with no expectation, so it takes every choice it owns before the next line: the lambda has a function type there, and a domain nothing decided is left for the line that applies it.
#[test]
fn a_lambda_bound_through_a_call_has_its_type_on_the_next_line() {
    let source = program(
        r#"
        let z = id((x: Nat) => x + 1);
        let open = id((x) => x);
        let closed: Byte = open(b);
        print(and(Nat/to_str(z(3)), Show/show(closed)))
        "#,
    );

    assert_eq!(run(&source), b"4 7");
}

// The type a lambda's annotations and body state is its own, a domain that names an earlier binder and a codomain that names one among them.
#[test]
fn a_lambda_bound_through_a_call_keeps_a_type_that_names_its_binders() {
    let source = program(
        r#"
        let poly = id((A: Type, x: A) => x);
        let through: Byte = poly(Byte, b);
        print(and(Nat/to_str(poly(Nat, 3)), Show/show(through)))
        "#,
    );

    assert_eq!(run(&source), b"3 7");
}

// The lambda with a domain left open is checked after the annotated one beside it, whichever is written first, and the numeral its domain reaches is realized at the type that one gives.
#[test]
fn a_numeral_in_a_lambdas_body_takes_the_type_a_lambda_beside_it_gives() {
    let source = program(
        r#"
        let left = first((y) => first(y, 5), (x: Byte) => x);
        let right = second((x: Byte) => x, (y) => first(y, 5));
        print(and(Show/show(left(b)), Show/show(right(b))))
        "#,
    );

    assert_eq!(run(&source), b"7 7");
}

// An annotation is written and no guess, and its parameter waits for nothing, so a literal beside the lambda is read at it whichever of the two is written first, whether the lambda leaves out a hidden parameter or not: a fold from `0` over integers needs no type written on its result, and a tuple literal has the labels the annotation gives it.
#[test]
fn a_literal_beside_an_annotated_lambda_takes_the_type_it_states() {
    let source = program(
        r#"
        let i: Int = -2;
        let on(@A: Type, body: (A) -> Bool, x: A) -> Bool => body(x);
        let over(@A: Type, body: (@X: Type, A) -> Bool, x: A) -> Bool => body(@Nat, x);
        let from(@A: Type, body: (A) -> Int, x: A) -> Int => body(x);
        let total = List/fold([i, i], 0, (x: Int, acc: Int) => x + acc);
        let same = on((n: Int) => n == n, 2);
        let too = over((n: Int) => n == n, 2);
        let summed = from((p: {x: Int, y: Int}) => p.x + p.y, (2, 3));
        print(Str/join([Int/to_str(total), Bool/to_str(same), Bool/to_str(too), Int/to_str(summed)], " "))
        "#,
    );

    assert_eq!(run(&source), b"-4 true true +5");
}

// A body reads its parameter at its annotation where the type its call expects is open in any way: applied to by a function the call completes to find, a field of a witness a default brings, or known by its former alone. A sequencing in it waits by itself for the region such a witness gives.
#[test]
fn a_body_reads_an_annotated_parameter_whose_expected_type_is_open() {
    let source = r#"
        use /std/{Nat, Bool, Option, Io, Str, List, Eq, print}
        use /std/ops/{Monad}
        concept Named(K: Type): Type { of: Type }
        satisfy Named(Nat) { of = Option(Nat) }
        concept Runs(S: Type): Type { On(Type) -> Type }
        satisfy Runs(Nat) { On(A) => Io/Try(Str, A) }
        concept Other(K: Type): Type { of: Type }
        satisfy Other(Nat) { of = List((@k: Nat, Nat) -> Nat) }
        let whole(@M: (Type) -> Type, @A: Type, m: M(A), f: (M(A)) -> Nat) -> Nat => f(m);
        let field(@A: Type, use Named(A), f: (Named/of(@A)) -> Nat, x: A) -> Nat => 0;
        let run(@S: Type, use Runs(S), @A: Type, s: S, x: A, f: (A) -> Runs/On(@S, Nat)) -> Nat => 0;
        let hidden(@A: Type, use Other(A), @B: Type, link: Eq()(Other/of(@A), List(B)), f: B, x: A) -> Nat => 0;
        induct Flag: (Bool) -> Type | flag(b: Bool): (b) end
        let Pick(b: Bool) -> Type => match b | true => {Nat, Nat} | false => Str end;
        let beneath(@b: Bool, f: (Option(Pick(b))) -> Nat, at: Flag(b)) -> Nat => 0;
        let two: Option(Nat) = Option/some(2);
        print(Nat/to_str(
            whole(two, (o: Option(Nat)) => match o | some(n) => n | none() => 0 end)
                + field((o: Option(Nat)) => match o | some(n) => n | none() => 0 end, 2)
                + run(3, 2, (n: Nat) => let () = print("")!; Io/Try/pure(n))
                + hidden(Eq/refl(), (n: Nat) => n, 2)
                + beneath((o: Option({Nat, Nat})) => match o | some(p) => p.0 | none() => 0 end, Flag/flag(true))))
        "#;

    assert_eq!(run(source), b"2");
}

// A parameter left unannotated waits for its type at the slot it fills, past the hidden ones the lambda leaves out: an argument beside the lambda gives it, and where that is a literal alone the literal's default does, whatever the body goes on to say.
#[test]
fn an_unannotated_parameter_waits_past_the_hidden_ones_before_it() {
    let shared = r#"
        use /std/{Nat, Int, Bool, Str, Show, print}
        concept Key(K: Type): Type { same(K, K) -> Bool }
        satisfy Key(Int) { same(a, b) => a == b }
        let i: Int = -2;
        let shown(@T: Type, body: (use Show(T), T) -> Str, x: T) -> Str => "read";
        let given(@T: Type, body: (use Key(T), T) -> Bool, x: T) -> Bool => true;
        let plain(@T: Type, body: (T) -> Bool, x: T) -> Bool => body(x);
        let pair: {Nat, Nat} = (2, 3);
        "#;

    assert_eq!(
        run(&format!(
            "{shared}print(shown((p) => Show/show(p.0), pair))"
        )),
        b"read"
    );
    for body in ["given((n) => Key/same(n, i), 2)", "plain((n) => n == i, 2)"] {
        let report = error(&format!("{shared}print(Bool/to_str({body}))"));
        assert!(report.contains("type mismatch"), "{body}: {report}");
    }
}

// Under two calls of its own the lambda is still the outer call's to settle: the annotated one beside it is read first, however deep the other stands.
#[test]
fn a_lambda_under_nested_calls_is_typed_by_the_lambda_beside_the_outermost() {
    let source = program(
        r#"
        let left = first(id(id((y) => first(y, 5))), (x: Byte) => x);
        let right = second((x: Byte) => x, id(id((y) => first(y, 5))));
        print(and(Show/show(left(b)), Show/show(right(b))))
        "#,
    );

    assert_eq!(run(&source), b"7 7");
}

// A settled lambda's body is read at a codomain left open, so a choice the body owns waits for the call as one in an argument does: a numeral, a tuple, a list, a lambda, a call and a match that is the body each take the type the lambda beside it gives, whichever of the two is written first.
#[test]
fn a_choice_in_a_settled_lambdas_body_takes_the_type_a_lambda_beside_it_gives() {
    let source = program(
        r#"
        let head(xs: List(Byte)) -> Byte => match xs | [] => b | [h, ..t] => h end;
        let numeral = and(
            Show/show(first((x: Byte) => 0, (y: Byte) => b)(b)),
            Show/show(second((y: Byte) => b, (x: Byte) => 0)(b)));
        let tuple = and(
            Show/show(first((x: Byte) => (0, x), (y: Byte) => (b, y))(b).0),
            Show/show(second((y: Byte) => (b, y), (x: Byte) => (0, x))(b).0));
        let list = and(
            Show/show(head(first((x: Byte) => [0, 1], (y: Byte) => [b])(b))),
            Show/show(head(second((y: Byte) => [b], (x: Byte) => [0, 1])(b))));
        let curried = and(
            Show/show(first((x: Byte) => (y: Byte) => 0, (x: Byte) => (y: Byte) => b)(b)(b)),
            Show/show(second((x: Byte) => (y: Byte) => b, (x: Byte) => (y: Byte) => 0)(b)(b)));
        let call = and(
            Show/show(first((x: Byte) => id(id(0)), (y: Byte) => b)(b)),
            Show/show(second((y: Byte) => b, (x: Byte) => id(id(0)))(b)));
        let matched = and(
            Show/show(first((x: Bool) => match x | true => 0 | false => 1 end, (y: Bool) => b)(c)),
            Show/show(second((y: Bool) => b, (x: Bool) => match x | true => 0 | false => 1 end)(c)));
        print(Str/join([numeral, tuple, list, curried, call, matched], " "))
        "#,
    );

    assert_eq!(run(&source), b"0 0 0 0 0 0 0 0 0 0 0 0");
}

// The codomain is born under the lambda's binders, so the type the body states may name them: bound through a call the lambda keeps a codomain that depends on its parameter, and two such lambdas beside each other are held to one.
#[test]
fn a_settled_lambdas_codomain_may_name_its_parameter() {
    let source = program(
        r#"
        induct Tagged: (Nat) -> Type | tag(n: Nat): (n) end
        let untag(@n: Nat, t: Tagged(n)) -> Nat => n;
        let dep = id((n: Nat) => Tagged/tag(n));
        let pair = first((n: Nat) => Tagged/tag(n), (m: Nat) => Tagged/tag(m));
        print(and(Nat/to_str(untag(dep(3))), Nat/to_str(untag(pair(4)))))
        "#,
    );

    assert_eq!(run(&source), b"3 4");

    let report = error(&program(
        r#"
        induct Tagged: (Nat) -> Type | tag(n: Nat): (n) end
        let pair = first((n: Nat) => Tagged/tag(n), (m: Nat) => Tagged/tag(m + 1));
        print("unreachable")
        "#,
    ));

    assert!(
        report.contains("type mismatch") && report.contains("Tagged(m + 1)"),
        "unexpected report:\n{report}"
    );
}

// A body no type can be given is refused in either order, bytes not adding, and each order has its own words. Read ahead of the lambda that gives its type, the operator waits with its literals, and the witness it waited for is what is missing. Read after it, the operator stands at a type it is known to have no meaning at, so what it comes to alone is what does not fit.
#[test]
fn a_body_the_other_lambdas_type_refuses_is_refused_in_either_order() {
    for (call, told) in [
        (
            "first((x: Byte) => 0 + 1, (y: Byte) => b)",
            vec!["wanted: `/std/ops/Add(Byte)`"],
        ),
        (
            "second((y: Byte) => b, (x: Byte) => 0 + 1)",
            vec!["type mismatch", "inferred: `Nat`", "expected: `Byte`"],
        ),
    ] {
        let report = error(&program(&format!(
            r#"
            let r = {call};
            print("unreachable")
            "#
        )));

        assert!(
            told.iter().all(|words| report.contains(words)),
            "unexpected report for `{call}`:\n{report}"
        );
    }
}

// Inference is local to a statement for a body's choice as for an argument's: the numeral takes its default where the call that settles its lambda completes, and the line after reads a function into `Nat`.
#[test]
fn a_choice_in_a_body_is_taken_where_its_lambdas_call_completes() {
    let report = error(&program(
        r#"
        let z = id((x: Byte) => 0);
        let h: (Byte) -> Byte = z;
        print("unreachable")
        "#,
    ));

    assert!(
        report.contains("inferred: `(x: Byte) -> Nat`")
            && report.contains("expected: `(Byte) -> Byte`"),
        "unexpected report:\n{report}"
    );
}

// A list's elements and a match's arms wait on one type as a call's arguments do.
#[test]
fn lambdas_in_a_list_and_in_a_match_type_each_other() {
    let source = program(
        r#"
        let listed = [(y) => first(y, 5), (x: Byte) => x];
        let chosen = match c | true => (y) => first(y, 5) | false => (x: Byte) => x end;
        let head(fs: List((Byte) -> Byte)) -> Str => match fs | [] => "none" | [f, ..t] => Show/show(f(b)) end;
        print(and(head(listed), Show/show(chosen(b))))
        "#,
    );

    assert_eq!(run(&source), b"7 7");
}

// A body that projects its parameter needs the parameter's shape, which the annotated lambda beside it states.
#[test]
fn a_lambda_that_projects_its_parameter_is_typed_by_the_annotated_one_beside_it() {
    let source = program(
        r#"
        let left = first((p) => p.0, (q: {Nat, Nat}) => q.1);
        let right = second((q: {Nat, Nat}) => q.1, (p) => p.0);
        print(and(Nat/to_str(left((1, 2))), Nat/to_str(right((1, 2)))))
        "#,
    );

    assert_eq!(run(&source), b"1 1");
}

// Only an expectation can supply a hidden binder, and a lambda bound by a `let` has none whether or not a call stands around it: a function type with one, handed to it by a later line, is refused after either binding.
#[test]
fn a_function_type_with_a_hidden_binder_is_refused_after_either_binding() {
    for binding in ["(x: Nat) => x", "id((x: Nat) => x)"] {
        let report = error(&program(&format!(
            r#"
            let z = {binding};
            let h: (@n: Nat, Nat) -> Nat = z;
            print("unreachable")
            "#
        )));

        assert!(
            report.contains("inferred: `(x: Nat) -> Nat`")
                && report.contains("expected: `(@n: Nat, Nat) -> Nat`"),
            "unexpected report for `{binding}`:\n{report}"
        );
    }
}

// Inference is local to a statement: the numeral the lambda's domain reaches takes its default where the call completes, and the line after reads a function over `Nat`.
#[test]
fn a_numeral_in_a_lambda_bound_through_a_call_is_its_default_on_the_next_line() {
    let report = error(&program(
        r#"
        let z = id((x) => first(x, 1));
        let h: (Byte) -> Byte = z;
        print("unreachable")
        "#,
    ));

    assert!(
        report.contains("inferred: `(x: Nat) -> Nat`")
            && report.contains("expected: `(Byte) -> Byte`"),
        "unexpected report:\n{report}"
    );
}

// A metavariable may outlive its statement where no choice is taken for it: a domain nothing decided is given by the line that uses the lambda.
#[test]
fn a_domain_nothing_decided_is_given_by_a_later_line() {
    let source = program(
        r#"
        let z = id((x) => x);
        let h: (Byte) -> Byte = z;
        print(Show/show(h(b)))
        "#,
    );

    assert_eq!(run(&source), b"7");
}

// And one nothing ever gives is reported at its parameter, as it is for a lambda no call stands around.
#[test]
fn a_domain_nothing_ever_gives_is_reported_at_its_parameter() {
    let report = error(&program(
        r#"
        let z = id((x) => x);
        print("unreachable")
        "#,
    ));

    assert!(
        report.contains("the type of the parameter `x` was never determined"),
        "unexpected report:\n{report}"
    );
}

// A lambda's own binder cannot be what an implicit argument of the call it is handed to stands for: the binder is bound inside the argument, and the implicit argument outside it. The refusal is the solution's, said as one, with where the binder is written.
#[test]
fn a_binder_an_implicit_argument_would_carry_out_of_its_lambda_is_out_of_scope() {
    let report = error(&program(
        r#"
        let apply(@A: Type, _: (X: Type, x: X) -> A) -> Type => A;
        let escaping: Type = apply((Y, x) => x);
        print("unreachable")
        "#,
    ));

    assert!(
        report.contains("binder out of scope")
            && report.contains("the implicit argument `A` of `apply` cannot be `Y`")
            && report.contains("`Y` is bound inside the argument, where `A` is not")
            && report.contains("`Y` is bound here"),
        "unexpected report:\n{report}"
    );
}

// The same holds where the value that names the binder leaves through a function generic over its monad, whose own implicit argument is then given both the outer one and that value's type.
#[test]
fn a_binder_carried_out_through_a_generic_pure_is_out_of_scope_as_through_any_other() {
    for pure in ["Io/pure", "Monad/pure"] {
        let report = error(&fill!(
            r#"
            use /std/{Nat, Io, print}
            use /std/ops/{Monad}
            struct Tagged(n: Nat): pub Type {
                Nat,
            }
            let tagged(n: Nat) -> Io(Tagged(n)) => Io/pure(Tagged { n });
            let with(@A: Type, body: (n: Nat) -> Io(A)) -> Io(A) => body(1);
            let main() -> Io({}) =>
                let kept = with((n) =>
                    let t = tagged(n)!;
                    ${pure}(t))!;
                print("unreachable");
            main()
            "#,
            pure
        ));

        assert!(
            report.contains("binder out of scope")
                && report.contains("the implicit argument `A` of `with` cannot be `Tagged(n)`")
                && report.contains("`n` is bound inside the argument, where `A` is not"),
            "unexpected report through `{pure}`:\n{report}"
        );
    }
}

/// A lambda a `let` binds is typed by its body where its parameter is left unannotated, as one bound through a call is: by what the body does with it, by a pattern of one type alone, and where neither says it by a later line.
#[test]
fn a_parameter_of_a_lambda_a_let_binds_is_typed_by_the_body() {
    for (lambda, argument) in [
        ("(n) => Nat/to_str(n)", "1"),
        ("(()) => \"1\"", "()"),
        ("(P { x }) => Nat/to_str(x)", "P { x = 1 }"),
        ("(s) => s", "\"1\""),
    ] {
        for bound in [lambda.to_string(), format!("id({lambda})")] {
            let source = program(&format!(
                "struct P: Type {{ x: Nat }}\nlet f = {bound};\nprint(f({argument}))"
            ));
            assert_eq!(run(&source), b"1", "{bound}");
        }
    }
}

/// A local function leaves a parameter's type out as a lambda does, and its body types it.
#[test]
fn a_parameter_of_a_local_function_is_typed_by_the_body() {
    let source = program("let f(n) => Nat/to_str(n);\nprint(f(1))");

    assert_eq!(run(&source), b"1");
}

/// A pattern of more types than one says none of them, so the parameter is asked for its type, though the next line would give it.
#[test]
fn a_pair_pattern_says_no_type_of_a_parameter() {
    let source = |parameter: &str| {
        program(&format!(
            "let f = ({parameter}) => \"1\";\nprint(f((1, 2)))"
        ))
    };

    let report = error(&source("(a, _)"));
    assert!(report.contains("undetermined type"), "{report}");
    assert_eq!(run(&source("(a, _): {Nat, Nat}")), b"1");
}

/// A function that runs an action states its monad: one whose parameter is left out takes none from a later line, as one whose parameter is written takes none.
#[test]
fn a_bound_function_takes_no_monad_from_a_later_line() {
    for parameter in ["s", "s: Str"] {
        let report = error(&program(&format!(
            "let f = ({parameter}) => print(s)!;\nf(\"never\")"
        )));
        assert!(
            report.contains("undetermined monad"),
            "{parameter}: {report}"
        );
    }
}
