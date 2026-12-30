//! A recursion not shown to end answers a type that has a value: the elaborator finds one as the group closes, for the certifier to type, and refuses the group, as the program's own fault, where it finds none.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_common::fill,
    curios_pipeline::{Judging, test_support::*},
    curios_surface::{Entrypoint, RootSource},
};

/// A program over `Never`, of which no value is found, whose `forged` would cast `5` to a `Str` by a proof the lemmas before it make of what `forged` is handed, written as `proof` over `parameters`.
fn forging(lemmas: &str, parameters: &str, proof: &str) -> String {
    fill!(
        r#"
use /std/{Nat, Eq, List, Str}
use /std/Bool/{False, True, Holds}

struct Never : Type { n : Nat, ok : Holds(n < 0) }

def cast(@A : Type, @B : Type, p : Eq()(A, B), x : A) -> B => match p | refl() => x end;

${lemmas}

pub def forged(${parameters}) -> Str => cast(match ${proof} end, 5);

/std/print("refuted")
"#,
        lemmas,
        parameters,
        proof
    )
}

// Each lemma is true of every function that returns, and proves `False` of one at `Never` that does not: the lemma is accepted, as its control shows, and handing it `never`, a recursion that does not end at a type of which no value is built, is refused at `never`. The lemmas are a proof read out of what a function answers, out of data, out of a part of what a function answers, through an index and through a law: none moves the verdict, which is asked where `never` is declared.
#[test]
fn a_recursion_at_a_type_with_no_value_is_refused_whatever_proof_it_is_handed_to() {
    for (lemmas, parameters, proof, handed) in [
        (
            "def refute(f : (Nat) -> Never) -> False => f(1).ok;",
            "g : (Nat) -> Never",
            "refute(g)",
            "never",
        ),
        (
            "def apply(@V : Type, v : V, h : (V) -> False) -> False => h(v);\n\ndef refute(f : (Nat) -> Never) -> False => apply(f(1), (n) => n.ok);",
            "g : (Nat) -> Never",
            "refute(g)",
            "never",
        ),
        (
            "induct Some(B : Type) : Prop | intro(v : B) end\n\ndef out(@B : Type, a : B, b : B, p : Eq(@B)(a, b)) -> Some(B) => match p | refl(@z) => Some/intro(z) end;\n\ndef refute(f : (Nat) -> Never) -> False => match out(f(1), f(1), Eq/refl()) | intro(v) => v.ok end;",
            "g : (Nat) -> Never",
            "refute(g)",
            "never",
        ),
        (
            "def mine(xs : List(Nat), g : (Nat) -> Never) -> List(Never) =>\n    match xs | [] => [] | [h, ..t] => [g(h), ..mine(t, g)] end;\n\ndef refute(xs : List(Nat), g : (Nat) -> Never, at : Holds(0 < List/length(mine(xs, g)))) -> False =>\n    match mine(xs, g) | [] => at | [h, .._] => h.ok end;",
            "g : (Nat) -> Never",
            "refute([1], g, True/qed())",
            "never",
        ),
        (
            "def refute(f : (List(Never)) -> List(Never), at : Holds(0 < List/length(f([])))) -> False =>\n    match f([]) | [] => at | [h, .._] => h.ok end;",
            "f : (List(Never)) -> List(Never), at : Holds(0 < List/length(f([])))",
            "refute(f, at)",
            "(_) => [never(0)], True/qed()",
        ),
        (
            "def only_empty(l : List(Never)) -> Prop => match l | [] => True | [_, .._] => False end;\n\ndef use_law(@A : Type, Q : (A) -> Prop, a : A, law : (a : A) -> Q(a)) -> Q(a) => law(a);\n\ndef handed(@A : Type, Q : (A) -> Prop, f : (A) -> A, law : (a : A) -> Q(a), x : A) -> Q(f(x)) => use_law(Q, f(x), law);\n\ndef each(l : List(Never)) -> only_empty(l) => match l | [] => True/qed() | [h, .._] => match h.ok end end;",
            "f : (List(Never)) -> List(Never), bad : (only_empty(f([]))) -> False",
            "bad(handed(only_empty, f, each, []))",
            "(_) => [never(0)], (p) => p",
        ),
    ] {
        let program = control(&forging(lemmas, parameters, proof), b"refuted");
        let handing = fill!(
            "def never(k : Nat) -> Never => never(k);\n\n/std/print(forged(${handed}))",
            handed
        );
        program
            .refused(&[("/std/print(\"refuted\")", handing.as_str())])
            .for_no_value("/never");
    }
}

// A recursion being checked gives no value to a loop it is handed to: `spin` takes the function its type names, `h` answering `Empty` of an `Ap(Tag(m, u(m)))`, whose one constructor holds a function and what it is applied to, so the value it would answer is `h(ap(u, m))`, and at `f` that calls `f(m + 1)` in `f(m + 1)`. `f` handing itself on is not shown to end, and owes a value of `E(n)`, which has none at a successor: so by its own name, by a declaration of its own that calls it back, and by the witness a goal resolves to. The control is handed another function, and `spin` has its value by the same reading.
#[test]
fn a_loop_takes_no_value_from_a_recursion_that_hands_itself_on() {
    let control = control(
        r#"
        use /std/{Nat}

        induct Empty : Type end

        def E(n : Nat) -> Type => match n | 0 => Nat | _ + 1 => Empty end;

        induct Tag(x : Nat, v : E(x)) : Type | tag() end
        induct Ap : (Type) -> Type | ap(g : (n : Nat) -> E(n), x : Nat) : (Tag(x, g(x))) end
        induct Packed(x : Nat, v : E(x)) : Type | packed(h : (Ap(Tag(x, v))) -> E(x + 1)) end

        def mk(x : Nat, v : E(x)) -> Packed(x, v) =>
            Packed/packed((a) => match a | ap(g, _) => g(x + 1) end);

        struct Key : Type {}
        concept Gives(K : Type) : Type { give : (n : Nat) -> E(n) }

        def spin(u : (n : Nat) -> E(n), m : Nat, h : (Ap(Tag(m, u(m)))) -> E(m + 1), k : Nat) -> E(m + 1) =>
            spin(u, m, h, k);

        pub def f(n : Nat, u : (n : Nat) -> E(n)) -> E(n) =>
            match n
            | 0 => 0
            | m + 1 => match mk(m, u(m)) | packed(h) => spin(u, m, h, 0) end
            end;

        /std/print("f")
        "#,
        b"f",
    );

    // A recursion goes by its first member in the order of names.
    for (handed, beside, first) in [
        ("f", "", "/f"),
        ("back", "pub def back(n : Nat) -> E(n) => f(n);", "/back"),
        (
            "((x : Nat) => Gives/give(@Key, x))",
            "satisfy Gives(Key) { give = f }",
            "/f",
        ),
    ] {
        control
            .refused(&[
                (", u : (n : Nat) -> E(n)) -> E(n)", ") -> E(n)"),
                ("mk(m, u(m))", &fill!("mk(m, ${handed}(m))", handed)),
                (
                    "spin(u, m, h, 0)",
                    &fill!("spin(${handed}, m, h, 0)", handed),
                ),
                (
                    "/std/print(\"f\")",
                    &fill!("${beside}\n\n        /std/print(\"f\")", beside),
                ),
            ])
            .for_no_value(first);
    }
}

// Nor where the loop's type names it outright: `spin`'s names `f`, which calls it, so the two are one recursion, which does not end, and `f` itself owes a value of `E(n)`, which has none at a successor.
#[test]
fn a_function_is_one_recursion_with_a_loop_whose_type_names_it() {
    control(
        r#"
        use /std/{Nat}

        induct Empty : Type end

        def E(n : Nat) -> Type => match n | 0 => Nat | _ + 1 => Empty end;

        induct Tag(x : Nat, v : E(x)) : Type | tag() end
        induct Ap : (Type) -> Type | ap(g : (n : Nat) -> E(n), x : Nat) : (Tag(x, g(x))) end
        induct Packed(x : Nat, v : E(x)) : Type | packed(h : (Ap(Tag(x, v))) -> E(x + 1)) end

        def mk(x : Nat, v : E(x)) -> Packed(x, v) =>
            Packed/packed((a) => match a | ap(g, _) => g(x + 1) end);

        pub def f(n : Nat, u : (n : Nat) -> E(n)) -> E(n) =>
            match n
            | 0 => 0
            | m + 1 => match mk(m, u(m)) | packed(h) => spin(m, u, h, 0) end
            end;

        def spin(m : Nat, u : (n : Nat) -> E(n), h : (Ap(Tag(m, u(m)))) -> E(m + 1), k : Nat) -> E(m + 1) =>
            spin(m, u, h, k);

        /std/print("f")
        "#,
        b"f",
    )
    .refused(&[
        (", u : (n : Nat) -> E(n)) -> E(n)", ") -> E(n)"),
        ("mk(m, u(m))", "mk(m, f(m))"),
        ("spin(m, u, h, 0)", "spin(m, h, 0)"),
        ("spin(m : Nat, u : (n : Nat) -> E(n), h : (Ap(Tag(m, u(m)))) ", "spin(m : Nat, h : (Ap(Tag(m, f(m)))) "),
        ("spin(m, u, h, k)", "spin(m, h, k)"),
    ])
    .for_no_value("/f");
}

// What a recursion answers has a value where one is built of it: a literal of a carrier, a function over its parameters, a tuple or a record of values, a family's constructor whose payload is built, what the scope gives, applied where it is a function, and an effect's carrier, which is stated. Each is the answer of a recursion that does not end, accepted. A proof's own recursion is refused whatever it answers, for reaching itself.
#[test]
fn a_recursion_answering_a_type_of_which_a_value_is_built_is_accepted() {
    control(
        r#"
        use /std/{Nat, Str, Bool, List, Option, Io}

        struct Pair : Type { left : Nat, right : Str }

        induct Tagged : (n : Nat) -> Type
        | tag(@n : Nat) : (n)
        end

        pub def number(k : Nat) -> Nat => number(k);
        pub def text(k : Nat) -> Str => text(k);
        pub def truth(k : Nat) -> Bool => truth(k);
        pub def list(k : Nat) -> List(Nat) => list(k);
        pub def maybe(@A : Type, k : Nat) -> Option(A) => maybe(k);
        pub def function(k : Nat) -> (Nat, Str) -> Bool => function(k);
        pub def tuple(k : Nat) -> {Nat, Bool} => tuple(k);
        pub def record(k : Nat) -> Pair => record(k);
        pub def indexed(k : Nat) -> Tagged(k) => indexed(k);
        pub def given(@A : Type, a : A, k : Nat) -> A => given(a, k);
        pub def applied(@A : Type, make : (Nat) -> A, k : Nat) -> A => applied(make, k);
        pub def field(@A : Type, p : {A, Nat}, k : Nat) -> A => field(p, k);
        pub def effect(@A : Type, k : Nat) -> Io(A) => effect(k);

        /std/print("built")
        "#,
        b"built",
    );
}

// What a recursion is refused for: a type that names no value, a parameter type the scope gives none of, a fold over types that stands unreduced, and a family met again inside itself. Each control spells the same recursion at a type of which a value is built.
#[test]
fn a_recursion_answering_a_type_of_which_no_value_is_built_is_refused() {
    for (source, prints, edits, at) in [
        (
            "use /std/{Nat}\ninduct Empty : Type end\npub def spin(k : Nat) -> Nat => spin(k);\n/std/print(\"spin\")\n",
            "spin",
            vec![("-> Nat => spin(k)", "-> Empty => spin(k)")],
            "/spin",
        ),
        (
            "use /std/{Nat}\npub def spin(@A : Type, a : A, k : Nat) -> A => spin(a, k);\n/std/print(\"spin\")\n",
            "spin",
            vec![(
                "a : A, k : Nat) -> A => spin(a, k)",
                "k : Nat) -> A => spin(k)",
            )],
            "/spin",
        ),
        (
            "use /std/{Nat, List}\ninduct Empty : Type end\npub def handed(xs : List(Nat)) -> List/fold([1], Nat, (_, t) => t) => handed(xs);\n/std/print(\"handed\")\n",
            "handed",
            vec![(
                "List/fold([1], Nat, (_, t) => t)",
                "List/fold(xs, Empty, (_, t) => t)",
            )],
            "/handed",
        ),
        (
            "use /std/{Nat}\ninduct Stream : Type | more(head : Nat, rest : () -> Stream) | stop() end\npub def from(n : Nat) -> Stream => Stream/more(n, () => from(n + 1));\n/std/print(\"from\")\n",
            "from",
            vec![(" | stop() end", " end")],
            "/from",
        ),
    ] {
        control(source, prints.as_bytes())
            .refused(&edits)
            .for_no_value(at);
    }
}

// What the rule costs, each beside the spelling that is accepted: a loop generic in what it answers is written answering an `Option`, or handed a value of what it answers; a record whose bound an answer meets only where a guard holds is written answering an `Option` of it; a value a proof holds is handed as a value; data that never ends is not written, a constructor that ends giving it a value.
#[test]
fn what_the_rule_costs_is_written_another_way() {
    for (source, prints, edits, at) in [
        (
            "use /std/{Option}\ninduct Step(S : Type, R : Type) : Type | again(s : S) | done(r : R) end\npub def iterate(@S : Type, @R : Type, step : (S) -> Step(S, R), s : S) -> Option(R) =>\n    match step(s) | again(t) => iterate(step, t) | done(r) => Option/some(r) end;\n/std/print(\"iterate\")\n",
            "iterate",
            vec![
                ("s : S) -> Option(R) =>", "s : S) -> R =>"),
                ("done(r) => Option/some(r)", "done(r) => r"),
            ],
            "/iterate",
        ),
        (
            "use /std/{Nat, Option, prove}\nuse /std/Bool/{Holds}\nstruct Positive : Type { n : Nat, ok : Holds(0 < n) }\npub def grow(p : Nat) -> Option(Positive) =>\n    match 0 < p | true => Option/some(Positive { n = p, ok = prove() }) | false => grow(p + 1) end;\n/std/print(\"grow\")\n",
            "grow",
            vec![
                ("-> Option(Positive) =>", "-> Positive =>"),
                (
                    "Option/some(Positive { n = p, ok = prove() })",
                    "Positive { n = p, ok = prove() }",
                ),
            ],
            "/grow",
        ),
        (
            "use /std/{Nat}\ninduct Has(A : Type) : Prop | has(a : A) end\npub def spin(@A : Type, @h : Has(A), a : A, n : Nat) -> A => spin(@A, @h, a, n);\n/std/print(\"spin\")\n",
            "spin",
            vec![(
                "a : A, n : Nat) -> A => spin(@A, @h, a, n)",
                "n : Nat) -> A => spin(@A, @h, n)",
            )],
            "/spin",
        ),
    ] {
        control(source, prints.as_bytes())
            .refused(&edits)
            .for_no_value(at);
    }
}

// A given function and a constructor are applied at the arguments the type asked holds where what each answers names its parameters: a monad's `pure` at `A` and `a` for `M(A)`, and at `Nat` and `0` for `F(Nat)`, a function handed in at `k` for `List/Sized(Nat, k)`, and a constructor whose payload is its index at `k`. Without the dictionary nothing gives a value of the monad, and where what is answered names the parameter under an operation the asked type does not hold, nothing is read and the loop is refused.
#[test]
fn a_value_is_applied_at_the_arguments_the_type_asked_names() {
    for (source, prints, edits, at) in [
        (
            "use /std/{Nat}\nuse /std/ops/{Monad}\npub def again(@M : (Type) -> Type, use Monad(M), @A : Type, a : A, k : Nat) -> M(A) => again(a, k);\n/std/print(\"again\")\n",
            "again",
            vec![("use Monad(M), ", "")],
            "/again",
        ),
        (
            "use /std/{Nat}\nuse /std/ops/{Monad}\npub def count(@F : (Type) -> Type, use Monad(F), k : Nat) -> F(Nat) => count(k);\n/std/print(\"count\")\n",
            "count",
            vec![("use Monad(F), ", "")],
            "/count",
        ),
        (
            "use /std/{Nat, List}\npub def fill(mk : (n : Nat) -> List/Sized(Nat, n), k : Nat) -> List/Sized(Nat, k) => fill(mk, k);\n/std/print(\"fill\")\n",
            "fill",
            vec![("-> List/Sized(Nat, n), k", "-> List/Sized(Nat, n + 1), k")],
            "/fill",
        ),
        (
            "use /std/{Nat}\ninduct Sing : (n : Nat) -> Type | at(n : Nat) : (n) end\npub def spin(k : Nat) -> Sing(k) => spin(k);\n/std/print(\"spin\")\n",
            "spin",
            vec![("at(n : Nat) : (n)", "at(n : Nat) : (n + 1)")],
            "/spin",
        ),
    ] {
        control(source, prints.as_bytes())
            .refused(&edits)
            .for_no_value(at);
    }
}

// A family or a structure met inside itself at a proper part of its instance is built again, and a given's parts are read the same way: `Twice(Nat)` inside `Twice(Twice(Nat))`, and `t.one.one` for an `A` out of `t : Twice(Twice(A))`. Met again at an instance that is no part of the last, `Nest(List(A))` inside `Nest(A)`, it is not built there, so the search ends and the group is refused for no value at once; its control has a constructor that ends.
#[test]
fn a_family_met_inside_itself_at_a_part_of_its_instance_is_built_again() {
    control(
        r#"
        use /std/{Nat}

        struct Twice(A : Type) : Type { one : A, two : A }

        pub def nested(k : Nat) -> Twice(Twice(Nat)) => nested(k);
        pub def read(@A : Type, t : Twice(Twice(A)), k : Nat) -> A => read(t, k);

        /std/print("built")
        "#,
        b"built",
    );
    control(
        "use /std/{Nat, List}\ninduct Nest(A : Type) : Type | leaf(x : A) | mk(x : A, rest : Nest(List(A))) end\npub def spin(k : Nat) -> Nest(Nat) => spin(k);\n/std/print(\"spin\")\n",
        b"spin",
    )
    .refused(&[("| leaf(x : A) ", "")])
    .for_no_value("/spin");
}

// The refusal is the program's own, told in words of its own at the declaration it is about: the recursion, what it answers past its parameters as its reader writes it, why it is not shown to end, with each call that hands nothing smaller on at its place, the rule, that an arm may show a value, and, where what it answers names a local, a parameter of its own, that a parameter at it would give it one. One at a type that names no local is told of no parameter, since no caller chooses that type. The type is quoted as it was written, an operator in it the operator.
#[test]
fn a_recursion_with_no_value_is_told_where_it_is_declared() {
    for (source, words) in [
        (
            "use /std/{print}\ninduct Step(S : Type, R : Type) : Type | again(s : S) | done(r : R) end\npub def iterate(@S : Type, @R : Type, step : (S) -> Step(S, R), s : S) -> R =>\n    match step(s) | again(t) => iterate(step, t) | done(r) => r end;\nprint(\"iterate\")\n",
            "no value\n│  `iterate` is not shown to end\n│  no value was found of the type it answers: `R`\n│  around the calls below no argument comes back smaller: `step` comes back at most `step` and `s` of no known size\n│  a recursion not shown to end must answer a type that has a value\n│  an arm that answers one, resting on no guard, would show it\n│  so would a parameter of that type\n│\n│  4 │     match step(s) | again(t) => iterate(step, t) | done(r) => r end;\n│    │                                 ^^^^^^^^^^^^^^^^\n│\n├─ `iterate` calls `iterate` here, `step` at most `step` and `s` smaller than `step`; 4:33\n│\n│  3 │ pub def iterate(@S : Type, @R : Type, step : (S) -> Step(S, R), s : S) -> R =>\n│    │         ^^^^^^^\n│\n└─ [error] 3:9",
        ),
        (
            "use /std/{Nat, print}\ninduct Empty : Type end\npub def spin(k : Nat) -> Empty => spin(k);\nprint(\"spin\")\n",
            "no value\n│  `spin` is not shown to end\n│  no value was found of the type it answers: `Empty`\n│  around the calls below no argument comes back smaller: `k` comes back at most `k`\n│  a recursion not shown to end must answer a type that has a value\n│  an arm that answers one, resting on no guard, would show it\n│\n│  3 │ pub def spin(k : Nat) -> Empty => spin(k);\n│    │                                   ^^^^^^^\n│\n├─ `spin` calls `spin` here, `k` at most `k`; 3:35\n│\n│  3 │ pub def spin(k : Nat) -> Empty => spin(k);\n│    │         ^^^^\n│\n└─ [error] 3:9",
        ),
        (
            "use /std/{Nat, print}\nuse /std/Bool/{Holds}\nstruct Never(n : Nat) : Type { ok : Holds(n < 0) }\npub def spin(m : Nat, k : Nat) -> Never(m + 1) => spin(m, k);\nprint(\"spin\")\n",
            "no value\n│  `spin` is not shown to end\n│  no value was found of the type it answers: `Never(m + 1)`\n│  around the calls below no argument comes back smaller: `m` comes back at most `m` and `k` at most `k`\n│  a recursion not shown to end must answer a type that has a value\n│  an arm that answers one, resting on no guard, would show it\n│  so would a parameter of that type\n│\n│  4 │ pub def spin(m : Nat, k : Nat) -> Never(m + 1) => spin(m, k);\n│    │                                                   ^^^^^^^^^^\n│\n├─ `spin` calls `spin` here, `m` at most `m` and `k` at most `k`; 4:51\n│\n│  4 │ pub def spin(m : Nat, k : Nat) -> Never(m + 1) => spin(m, k);\n│    │         ^^^^\n│\n└─ [error] 4:9",
        ),
    ] {
        assert_eq!(error(source), words);
    }
}

/// A proof by recursion whose descent is not seen is told the call that hands nothing smaller on, and what that call hands on: the value it is asked for is no advice for a proof meant to descend.
#[test]
fn a_proof_whose_descent_is_not_seen_is_told_the_call_it_goes_round() {
    let source = r#"
        use /std/{Nat}
        induct Acc: (Nat) -> Prop | intro(x: Nat, below: (y: Nat) -> Acc(y)): (x) end
        pub def all(x: Nat) -> Acc(x) => Acc/intro(x, (y) => all(y));
        /std/print("all")
        "#;
    let report = error(source);

    assert!(
        report.starts_with(
            "no value\n│  `all` is not shown to end\n│  no value was found of the type it answers: `Acc(x)`\n│  around the calls below no argument comes back smaller: `x` comes back of no known size\n"
        ),
        "{report}"
    );
    assert!(
        report.contains("├─ `all` calls `all` here, `x` of no known size; "),
        "{report}"
    );
}

/// A recursion that leaves a sort to its caller is judged once, its sort open, and one with no value there is refused as any other is, in the words of the program's own fault.
#[test]
fn a_recursion_with_no_value_at_a_sort_left_to_its_caller_is_told_as_any_other() {
    for (declared, words) in [
        (
            "def last(@A: Sort, n: Nat) -> A => last(n);",
            "`last` is not shown to end\n│  no value was found of the type it answers: `A`",
        ),
        (
            "def last(@A: Sort, a: A, n: Nat) -> Empty => last(a, n);",
            "`last` is not shown to end\n│  no value was found of the type it answers: `Empty`",
        ),
    ] {
        let report = error(&fill!(
            r#"
            use /std/{Nat}
            induct Empty: Type end
            ${declared}
            /std/print("last")
            "#,
            declared
        ));

        assert!(
            report.starts_with(&format!("no value\n│  {words}\n"))
                && !report.contains("a bug of the compiler's"),
            "{report}"
        );
    }
}

/// What a recursion answers is told as a program writes it, on one line, whatever lines its declaration ran over.
#[test]
fn what_a_recursion_answers_is_told_on_one_line_wherever_it_was_written() {
    let report = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        struct Never(n: Nat): Type { ok: Holds(n < 0) }
        def loop(m: Nat) -> Never(
            m + 1
        ) => loop(m);
        /std/print("loop")
        "#,
    );

    assert!(
        report.contains("no value was found of the type it answers: `Never(m + 1)`"),
        "{report}"
    );
}

/// A loop at a proposition the prover answers is accepted, its proof the value: `n < 4` of `n < 3`. Of `n < 5` it proves nothing, and the loop is refused.
#[test]
fn a_recursion_at_a_proposition_that_is_proved_is_accepted() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        pub def weaker(n: Nat, @h: Holds(n < 3)) -> Holds(n < 4) => weaker(n, @h);

        /std/print("proved")
        "#,
        b"proved",
    )
    .refused(&[("Holds(n < 3)", "Holds(n < 5)")])
    .for_no_value("/weaker");
}

/// A value that fits only where one level is no higher than another states that of the declaration, as an arm answering it does: `Held` holds the `P` a loop is given, or the `carrier` of a `Held` it is given, and the loop is accepted at the scheme it has with the value for an arm.
#[test]
fn a_value_that_ties_two_levels_ties_them_as_an_arm_answering_it_does() {
    let scheme = |parameters: &str, handed: &str, value: Option<&str>| {
        let looped = fill!("d(${handed}, n)", handed);
        let source = fill!(
            r#"
            use /std/{Nat}

            pub struct Held: pub Type { carrier: Prop, size: Nat }
            pub def d(${parameters}, n: Nat) -> Held => ${body};

            /std/print("held")
            "#,
            parameters,
            body = match value {
                None => looped,
                Some(value) => fill!(
                    "match n == 7 | true => ${value} | false => ${looped} end",
                    value,
                    looped
                ),
            }
        );
        let entrypoint = source.parse::<Entrypoint>().expect("the fixture parses");
        let program = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
            .expect("the fixture type-checks")
            .program;
        assert_eq!(
            recheck_with_prelude(&program, &Judging::default()),
            Vec::new()
        );

        program
            .declarations
            .items
            .iter()
            .flat_map(|item| item.definitions())
            .find(|definition| definition.name == global("/d"))
            .expect("the program defines `/d`")
            .universe_context
    };

    for (parameters, handed, value) in [
        ("@P: Prop", "@P", "Held { carrier = P, size = 0 }"),
        (
            "otherwise: Held",
            "otherwise",
            "Held { carrier = otherwise.carrier, size = 0 }",
        ),
    ] {
        let arm = scheme(parameters, handed, Some(value));
        assert!(!arm.constraints.is_empty(), "`{value}` ties no two levels");
        assert_eq!(scheme(parameters, handed, None), arm, "`{value}`");
    }
}

/// An arm settles which of two levels stands higher. `g(A)` and `h(A)` each hold `A` no higher than what the function ranges over, and `used` hands a type that names its `g`, so only a loop whose value is made by `h` serves it: the arm says so under either order of the two, where a value found goes by the order.
#[test]
fn an_arm_settles_which_function_a_level_stands_under() {
    for (parameters, handed) in [
        (
            "g: (X: Type) -> Held(X), h: (X: Type) -> Held(X), ",
            "g, h, ",
        ),
        (
            "h: (X: Type) -> Held(X), g: (X: Type) -> Held(X), ",
            "h, g, ",
        ),
    ] {
        control(
            &fill!(
                r#"
                use /std/{Nat}

                induct Held(A: Type): pub Type | held(a: A) end
                def ty(@Z: Type, _z: Z) -> Type => Z;
                pub def spin(A: Type, ${parameters}n: Nat) -> Held(A) =>
                    match n == 7 | true => h(A) | false => spin(A, ${handed}n + 1) end;
                pub def used(g: (X: Type) -> Held(X), h: (X: Type) -> Held(X)) -> Held(ty(g)) => spin(ty(g), ${handed}0);

                /std/print("held")
                "#,
                parameters,
                handed
            ),
            b"held",
        )
        .refused(&[("true => h(A)", "true => g(A)")]);
    }
}

/// A value is made once for each type and held wherever it is asked, by both checkers: a loop answering a record of sixty levels, each holding the one below twice, is accepted, where one made at each path to it would be made 2⁶⁰ times.
#[test]
fn a_value_is_made_once_for_a_type_met_on_many_paths() {
    let records = (1..=60)
        .map(|level| {
            fill!(
                "struct R${level}: Type { left: R${below}, right: R${below} }\n",
                level,
                below = level - 1
            )
        })
        .collect::<String>();

    control(
        &fill!(
            "use /std/{Nat}\nstruct R0: Type { size: Nat }\n${records}pub def spin(n: Nat) -> R60 => spin(n);\n/std/print(\"spin\")\n",
            records
        ),
        b"spin",
    );
}

/// A type of which nothing is made is asked once as well: a family of sixty levels, each constructor of each level holding the one below, which at last holds a proof that a number is below `0`, is found to have no value where asking it on every path to it would ask 2⁶⁰ times. So the loop is accepted by the constructor beside it, and refused without that one.
#[test]
fn a_type_with_no_value_is_asked_once_however_many_paths_reach_it() {
    let families = (1..=60)
        .map(|level| {
            fill!(
                "induct T${level}: Type | a(x: T${below}) | b(x: T${below}, n: Nat) end\n",
                level,
                below = level - 1
            )
        })
        .collect::<String>();

    control(
        &fill!(
            "use /std/{Nat}\nuse /std/Bool/{Holds}\nstruct T0: Type { n: Nat, @ok: Holds(n < 0) }\n${families}induct Top: Type | a(x: T60) | c() end\npub def spin(n: Nat) -> Top => spin(n);\n/std/print(\"spin\")\n",
            families
        ),
        b"spin",
    )
    .refused(&[(" | c() end", " end")])
    .for_no_value("/spin");
}

/// A type of which nothing is made is asked once under functions too: at each of sixty levels, two families each hold a function that answers the one below or the other, so asking it under every function would ask 2⁶⁰ times. A function handed a number brings nothing to make a value of that is not had outside it, so what has none there has none under it. The loop is accepted by the constructor beside them, and refused without that one.
#[test]
fn a_type_with_no_value_is_asked_once_under_every_function() {
    let families = (1..=60)
        .map(|level| {
            ["T", "U"]
                .map(|family| {
                    fill!(
                        "induct ${family}${level}: Type | a(f: (Nat) -> T${below}) | b(f: (Nat) -> U${below}) end\n",
                        family,
                        level,
                        below = level - 1
                    )
                })
                .concat()
        })
        .collect::<String>();

    control(
        &fill!(
            "use /std/{Nat}\nuse /std/Bool/{Holds}\nstruct T0: Type { n: Nat, @ok: Holds(n < 0) }\nstruct U0: Type { n: Nat, @ok: Holds(n < 0) }\n${families}induct Top: Type | a(x: T60) | c() end\npub def spin(n: Nat) -> Top => spin(n);\n/std/print(\"spin\")\n",
            families
        ),
        b"spin",
    )
    .refused(&[(" | c() end", " end")])
    .for_no_value("/spin");
}

/// A function that brings what nothing outside it gives may answer what has no value outside: `Never` is had from the `never` a function is handed, though it was asked first where nothing gives one, and the function that is handed a number instead has none to answer.
#[test]
fn a_type_with_no_value_is_asked_again_under_a_function_that_brings_one() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        struct Never: Type { n: Nat, @ok: Holds(n < 0) }
        induct Top: Type | first(never: Never) | then(f: (Never) -> Never) end
        pub def spin(n: Nat) -> Top => spin(n);

        /std/print("spin")
        "#,
        b"spin",
    )
    .refused(&[("f: (Never)", "f: (Nat)")])
    .for_no_value("/spin");
}

/// The fields of a parameter are walked once at each type they have: `r` holds two records of the level below at each of sixty levels, and no `A` in any of them, before `a` is reached.
#[test]
fn what_a_parameter_holds_is_walked_once_at_each_type() {
    let records = (1..=60)
        .map(|level| {
            fill!(
                "struct R${level}: Type { left: R${below}, right: R${below} }\n",
                level,
                below = level - 1
            )
        })
        .collect::<String>();

    control(
        &fill!(
            "use /std/{Nat}\nstruct R0: Type { size: Nat }\n${records}pub def spin(@A: Type, a: A, r: R60, n: Nat) -> A => spin(a, r, n);\n/std/print(\"spin\")\n",
            records
        ),
        b"spin",
    )
    .refused(&[("a: A, ", ""), ("spin(a, r", "spin(@A, r")])
    .for_no_value("/spin");
}

/// The scope is asked for a value of a type on the way to one, so that `g(f(a))` is had where a proof `p` is about it and nothing else goes with `p`. Without the proof nothing does.
#[test]
fn a_value_made_of_another_of_its_type_is_tried() {
    for (parameters, handed, proved) in [
        ("a: A, f: (A) -> A, g: (A) -> A, ", "a, f, g, ", "g(f(a))"),
        ("a: A, f: (A) -> A, g: (A) -> A, ", "a, f, g, ", "f(g(a))"),
        ("f: (A) -> A, a: A, g: (A) -> A, ", "f, a, g, ", "f(g(a))"),
        ("g: (A) -> A, f: (A) -> A, a: A, ", "g, f, a, ", "f(a)"),
    ] {
        control(
            &fill!(
                r#"
                use /std/{Nat}

                pub def spin(@A: Type, @P: (A) -> Type, ${parameters}p: P(${proved}), n: Nat) -> {x: A, P(x)} =>
                    spin(@A, @P, ${handed}p, n + 1);

                /std/print("proved")
                "#,
                parameters,
                proved,
                handed
            ),
            b"proved",
        )
        .refused(&[(&fill!("p: P(${proved}), n: Nat", proved), "p: Nat, n: Nat")])
        .for_no_value("/spin");
    }
}

/// A function that hands a parameter is built without a value of the parameter's type being looked for: `0` is the first number a search builds a `Ripe` of, whose proof counts down from a hundred million, and no number of its search meets `Six`.
#[test]
fn no_value_is_looked_for_of_what_a_function_is_handed() {
    for (handed, answered, given) in [
        ("Ripe", "Nat", ""),
        (
            "Six",
            "Between(low, high)",
            "p: Nat, q: Nat, r: Nat, s: Nat, t: Nat, low: Nat, high: Nat, @order: Holds(low <= high), ",
        ),
    ] {
        control(
            &fill!(
                r#"
                use /std/{Nat}
                use /std/Bool/{Holds}

                def down(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => down(k) end;
                pub struct Ripe: pub Type { n: Nat, @ok: Holds(down(100000000 - n) == 0) }
                pub struct Six: pub Type { a: Nat, b: Nat, c: Nat, d: Nat, e: Nat, g: Nat, @ok: Holds(a + b + c + d + e + g == 1) }
                pub struct Between(low: Nat, high: Nat): pub Type { at: Nat, @above: Holds(low <= at), @below: Holds(at <= high) }
                pub def serve(${given}n: Nat) -> (${handed}) -> ${answered} => serve(${passed}n + 1);

                /std/print("serve")
                "#,
                given,
                handed,
                answered,
                passed = match given {
                    "" => "",
                    _ => "p, q, r, s, t, low, high, @order, ",
                }
            ),
            b"serve",
        );
    }
}

/// The scope is asked for a value of a type on the way to one a stated number of times: forty functions from `A` to `A` and no `A` are refused, told that the search stopped, where trying them in every order would try more than any budget allows. One is had with an `a: A` beside them, and from a function that is handed one of them.
#[test]
fn the_scope_is_asked_so_many_times_on_the_way_to_a_value() {
    let functions = (0..40)
        .map(|at| fill!("f${at}: (A) -> A, ", at))
        .collect::<String>();
    let handed = (0..40).map(|at| fill!("f${at}, ", at)).collect::<String>();
    let source = |parameter: &str, name: &str| {
        fill!(
            "use /std/{Nat}\npub def spin(@A: Type, ${parameter}${functions}n: Nat) -> A => spin(@A, ${name}${handed}n);\n/std/print(\"spin\")\n",
            parameter,
            name,
            functions,
            handed
        )
    };

    control(&source("a: A, ", "a, "), b"spin")
        .refused(&[("a: A, ", ""), ("@A, a, ", "@A, ")])
        .for_no_value("/spin");
    control(&source("g: ((A) -> A) -> A, ", "g, "), b"spin");
}

/// What a type lacks while another is being built it may have past it: `X` holds an `A`, so it has no value inside the first constructor of `A`, and has one where `A` is built by its second. A loop answering both is accepted, and refused where that second constructor asks for an `X`.
#[test]
fn a_type_with_no_value_inside_another_is_asked_again_past_it() {
    control(
        r#"
        use /std/{Nat}
        induct A: Type | first(x: X) | last() end
        induct X: Type | x(a: A, n: Nat) end
        struct Top: Type { a: A, x: X }
        pub def spin(n: Nat) -> Top => spin(n);

        /std/print("spin")
        "#,
        b"spin",
    )
    .refused(&[("last()", "last(x: X)")])
    .for_no_value("/spin");
}

// A field is chosen again where a later one that rests on it has no value: `Found(p)` holds a number and a proof that `p` holds of it, which `0` does not have and the `at` a search is handed beside its proof does, and `Between(low, high)` two proofs about one number, the second of which `low` alone meets. Handed no such number, or no proof between the bounds, neither has a value.
#[test]
fn a_field_is_chosen_again_where_a_later_one_rests_on_it() {
    for (source, prints, edits, at) in [
        (
            "use /std/{Nat, Bool}\nuse /std/Bool/{Holds}\nstruct Found(p: (Nat) -> Bool): Type { at: Nat, @ok: Holds(p(at)) }\npub def search(p: (Nat) -> Bool, at: Nat, @ok: Holds(p(at)), n: Nat) -> Found(p) =>\n    match p(n) | true => Found { at = n } | false => search(p, at, @ok, n + 1) end;\n/std/print(\"search\")\n",
            "search",
            vec![
                ("at: Nat, @ok: Holds(p(at)), n: Nat", "at: Nat, n: Nat"),
                ("search(p, at, @ok, n + 1)", "search(p, at, n + 1)"),
            ],
            "/search",
        ),
        (
            "use /std/{Nat}\nuse /std/Bool/{Holds}\nstruct Between(low: Nat, high: Nat): Type { at: Nat, @above: Holds(low <= at), @below: Holds(at <= high) }\npub def within(low: Nat, high: Nat, @order: Holds(low <= high), n: Nat) -> Between(low, high) => within(low, high, @order, n + 1);\n/std/print(\"within\")\n",
            "within",
            vec![
                ("@order: Holds(low <= high), n: Nat", "n: Nat"),
                (
                    "within(low, high, @order, n + 1)",
                    "within(low, high, n + 1)",
                ),
            ],
            "/within",
        ),
    ] {
        control(source, prints.as_bytes())
            .refused(&edits)
            .for_no_value(at);
    }
}

/// The search that chooses a field again ends well before the budget: a proof resting on six numbers, each `0` or one of six parameters, is asked at a stated number of the 7⁶ choices and the loop is refused for no value. The control's proof holds of the first.
#[test]
fn a_search_that_chooses_again_stops_short_of_every_choice() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        struct Six: Type { a: Nat, b: Nat, c: Nat, d: Nat, e: Nat, g: Nat, @ok: Holds(a <= a + b + c + d + e + g) }
        pub def f(p: Nat, q: Nat, r: Nat, s: Nat, t: Nat, n: Nat) -> Six => f(p, q, r, s, t, n + 1);

        /std/print("six")
        "#,
        b"six",
    )
    .refused(&[(
        "Holds(a <= a + b + c + d + e + g)",
        "Holds(a + b + c + d + e + g + 1 < a)",
    )])
    .for_no_value("/f");
}

/// A search that stopped at the choices it may make says so, and one that came to its end does not.
#[test]
fn a_search_that_stopped_is_told_as_one_that_did() {
    let six = "use /std/{Nat}\nuse /std/Bool/{Holds}\nstruct Six: Type { a: Nat, b: Nat, c: Nat, d: Nat, e: Nat, g: Nat, @ok: Holds(a + b + c + d + e + g + 1 < a) }\npub def f(p: Nat, q: Nat, r: Nat, s: Nat, t: Nat, n: Nat) -> Six => f(p, q, r, s, t, n + 1);\n/std/print(\"six\")\n";
    let stopped = "│  the search for one stopped after 1024 choices, short of its end\n";

    let report = error(six);
    assert!(
        report.starts_with("no value\n│  `f` is not shown to end\n│  no value was found of the type it answers: `Six`\n") && report.contains(stopped),
        "{report}"
    );
    let report = error(
        &six.replace("p: Nat, q: Nat, r: Nat, s: Nat, t: Nat, ", "")
            .replace("p, q, r, s, t, ", ""),
    );
    assert!(
        report.starts_with("no value\n") && !report.contains(stopped),
        "{report}"
    );
}

/// A search that gave up on a proof it needed says so, where the prover stopped at a bound of its own: over sixteen numbers each it runs out of rows, and over two it shows the bound, so a value is found.
#[test]
fn a_search_that_gave_up_on_a_proof_is_told_as_one_that_did() {
    let program = |numbers: usize| {
        let one_of = |name: &str| {
            let asked = (0..numbers)
                .map(|value| format!("{name} == {value}"))
                .collect::<Vec<_>>();
            asked.join(" || ")
        };

        fill!(
            r#"
            use /std/{Nat}
            use /std/Bool/{Holds}
            struct Sum(a: Nat, b: Nat, c: Nat): Type { m: Nat, @ok: Holds(a + b + c <= 45) }
            pub def f(a: Nat, b: Nat, c: Nat, @ha: Holds(${first}), @hb: Holds(${second}), @hc: Holds(${third}), n: Nat) -> Sum(a, b, c) =>
                f(a, b, c, @ha, @hb, @hc, n + 1);
            /std/print("ok")
            "#,
            first = one_of("a"),
            second = one_of("b"),
            third = one_of("c"),
        )
    };

    let report = error(&program(16));
    assert!(
        report.starts_with("no value\n")
            && report
                .contains("│  the search for one gave up on a proof it needed, short of its end\n"),
        "{report}"
    );
    assert_eq!(typecheck(&program(2)), Ok(()));
}

/// A budget spent looking for a value is told with the recursion it was looked for, and that an arm would show one: `wait` answers a `Ripe` in no arm, and the proof that `0` is one counts down from four thousand, which the default budget computes and a smaller does not.
#[test]
fn a_budget_spent_on_the_search_is_told_with_what_it_was_for() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        def down(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => down(k) end;
        struct Ripe: Type { n: Nat, @ok: Holds(down(4000 - n) == 0) }
        pub def wait(n: Nat) -> Ripe => wait(n + 1);

        /std/print("ripe")
        "#;
    control(source, b"ripe");

    let report = typecheck_within(20_000, source).expect_err("the proof is past that budget");
    assert!(
        report.starts_with("budget spent\n")
            && report.contains(
                "│  looking for a value of what `wait` answers, `Ripe`\n│  a recursion not shown to end must answer a type that has a value\n│  an arm that answers one, resting on no guard, would show it\n"
            ),
        "{report}"
    );
}

// What an arm of a loop answers is a value, one no search builds among them: `Positive { n = 7 }`, whose bound `0` does not meet, and a list of two. Each is refused with that arm taken out. An answer that holds only under its arm's guard is no value, `n` as a `Positive` where `0 < n`, and neither is one that names the loop.
#[test]
fn what_an_arm_answers_is_a_value() {
    let positive = "use /std/{Nat}\nuse /std/Bool/{Holds}\nstruct Positive: Type { n: Nat, @ok: Holds(0 < n) }\npub def up(n: Nat) -> Positive =>\n    match n == 7 | true => Positive { n = 7 } | false => up(n + 1) end;\n/std/print(\"up\")\n";
    for (source, prints, edits, at) in [
        (
            positive,
            "up",
            vec![("| true => Positive { n = 7 }", "| true => up(n + 2)")],
            "/up",
        ),
        (
            positive,
            "up",
            vec![
                ("match n == 7", "match 0 < n"),
                ("Positive { n = 7 }", "Positive { n = n }"),
            ],
            "/up",
        ),
        (
            positive,
            "up",
            vec![("Positive { n = 7 }", "Positive { n = up(n).n }")],
            "/up",
        ),
        // An arm no value reaches is dropped as the loop is elaborated, and shows nothing.
        (positive, "up", vec![("match n == 7", "match false")], "/up"),
        (
            "use /std/{Nat, List}\npub def settle(n: Nat) -> List/Sized(Nat, 2) =>\n    match n == 7\n    | true => List/Sized/cons(1, List/Sized/cons(2, List/Sized/nil()))\n    | false => settle(n + 1)\n    end;\n/std/print(\"settle\")\n",
            "settle",
            vec![(
                "| true => List/Sized/cons(1, List/Sized/cons(2, List/Sized/nil()))",
                "| true => settle(n + 2)",
            )],
            "/settle",
        ),
        // The search builds no proposition, so an arm is what shows one.
        (
            "use /std/{Nat}\nuse /std/Bool/{True}\npub def claim(n: Nat) -> Prop => match n == 7 | true => True | false => claim(n + 1) end;\n/std/print(\"claim\")\n",
            "claim",
            vec![("| true => True", "| true => claim(n + 2)")],
            "/claim",
        ),
    ] {
        control(source, prints.as_bytes())
            .refused(&edits)
            .for_no_value(at);
    }
}

/// A value may name a member that has one, whatever the two are named: `atom` shows its value in an arm and `group` answers `atom`, and so does it answer `word`, which its own name stands before. A third, `all`, answers `group`, and has one once `group` does. Members that only answer one another show none, under either name.
#[test]
fn a_member_answering_one_that_has_a_value_has_it() {
    for shows in ["atom", "word"] {
        control(
            &fill!(
                r#"
                use /std/{Nat}
                use /std/Bool/{Holds}

                struct Positive: Type { n: Nat, @ok: Holds(0 < n) }
                pub def ${shows}(n: Nat) -> Positive => match n == 7 | true => Positive { n = 7 } | false => all(n + 1) end;
                pub def group(n: Nat) -> Positive => ${shows}(n + 1);
                pub def all(n: Nat) -> Positive => group(n + 1);

                /std/print("shown")
                "#,
                shows
            ),
            b"shown",
        )
        .refused(&[("| true => Positive { n = 7 }", "| true => all(n)")])
        .for_no_value("/all");
    }
}

/// A member's value names none whose signature names the member, which stands after it: `kind` is handed a function out of `at(n)`, so what `at` answers of `kind` is no value of `at`, though `kind` has one. `at` is accepted by its other arm, and refused where that one shows none.
#[test]
fn a_member_takes_no_value_from_one_whose_signature_names_it() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        pub def at(n: Nat) -> Prop => match n == 7 | true => True | false => kind(n, (_: at(n)) => 0) end;
        pub def kind(n: Nat, _: (at(n)) -> Nat) -> Prop => match n == 3 | true => True | false => at(n + 1) end;

        /std/print("at")
        "#,
        b"at",
    )
    .refused(&[("| true => True | false => kind", "| true => at(n + 2) | false => kind")])
    .for_no_value("/at");
}

/// A value that leaves the sorts of a loop to its caller is taken ahead of one that does not: `g(A)` fits `Held(A)` where `A` is a `Type`, or holds its sort and `g`'s one, so `h` is what `spin` is given under either order of its parameters, and it is used at a proposition beside a `g` over types.
#[test]
fn a_value_leaves_the_sorts_to_the_caller_where_one_does() {
    for sort in ["Type", "Sort"] {
        for (parameters, handed) in [
            (
                fill!("h: Held(A), g: (X: ${sort}) -> Held(X), ", sort),
                "h, g, ",
            ),
            (
                fill!("g: (X: ${sort}) -> Held(X), h: Held(A), ", sort),
                "g, h, ",
            ),
        ] {
            control(
                &fill!(
                    r#"
                    use /std/{Nat}

                    induct Held(A: Sort): pub Type | held(a: A) end
                    induct Yes: pub Prop | yes() end
                    pub def spin(@A: Sort, ${parameters}n: Nat) -> Held(A) => spin(@A, ${handed}n + 1);
                    pub def used(h: Held(Yes), g: (X: Type) -> Held(X)) -> Held(Yes) => spin(@Yes, ${handed}0);

                    /std/print("held")
                    "#,
                    parameters,
                    handed
                ),
                b"held",
            );
        }
    }
}

/// A value nobody wrote holds no two sorts of a loop one. `g(A)` and `h(A)` are each a `Held(A)` that would hold the sort of `A` and a function's one, and which was taken would go by the order of the parameters: the call of `used` would be refused under one order and accepted under the other. The refusal names one, and an arm that answers `g(A)` is a term of the author's that ties the two, whatever stands beside it, as `once` does.
#[test]
fn a_value_that_would_tie_two_sorts_is_written_and_not_found() {
    for (parameters, handed, given) in [
        (
            "g: (X: Sort) -> Held(X), h: (X: Sort) -> Held(X), ",
            "g, h, ",
            "p, t, ",
        ),
        (
            "h: (X: Sort) -> Held(X), g: (X: Sort) -> Held(X), ",
            "h, g, ",
            "t, p, ",
        ),
    ] {
        control(
            &fill!(
                r#"
                use /std/{Nat}

                induct Held(A: Sort): pub Type | held(a: A) end
                induct Yes: pub Prop | yes() end
                pub def once(@A: Sort, g: (X: Sort) -> Held(X)) -> Held(A) => g(A);
                pub def spin(@A: Sort, ${parameters}n: Nat) -> Held(A) =>
                    match n == 7 | true => g(A) | false => spin(@A, ${handed}n + 1) end;
                pub def used(p: (X: Prop) -> Held(X), t: (X: Type) -> Held(X)) -> Held(Yes) => spin(@Yes, ${given}0);

                /std/print("held")
                "#,
                parameters,
                handed,
                given
            ),
            b"held",
        )
        .refused(&[("true => g(A)", &fill!("true => spin(@A, ${handed}n)", handed))])
        .for_no_value("/spin");
    }
}

/// What stands in the way of a value is told: one that would hold two sorts one is named with the arm that would answer it, and one that would decide a sort is refused as any definition that decides one is.
#[test]
fn a_loop_without_a_value_for_its_sorts_is_told_what_one_would_do() {
    let spin = |handed: &str| {
        error(&fill!(
            r#"
            use /std/{Nat}

            induct Held(A: Sort): pub Type | held(a: A) end
            pub def spin(@A: Sort, g: (X: ${handed}) -> Held(X), n: Nat) -> Held(A) => spin(@A, g, n + 1);

            /std/print("held")
            "#,
            handed
        ))
    };
    let tying = spin("Sort");
    assert!(
        tying.starts_with("no value\n")
            && tying.contains(
                "`g(A)` is a value of the type it answers, `Held(A)`, but makes two of its `Sort`s one"
            )
            && tying.contains("an arm that answers `g(A)` would show it, and make them one"),
        "{tying}"
    );

    let deciding = spin("Type");
    assert!(
        deciding.starts_with("sort decided\n")
            && deciding.contains("this `Sort` can only be `Type`"),
        "{deciding}"
    );
}

/// The looking that words a refusal decides nothing, so where it spends the budget the loop is refused for what it lacks, and the report says that it was cut short: `g(A)` would hold two sorts one, and the proof beside it is past what is left.
#[test]
fn a_refusal_whose_wording_spends_the_budget_says_so() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        def down(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => down(k) end;
        induct Held(A: Sort): pub Type | held(a: A) end
        struct Ripe: Type { n: Nat, @ok: Holds(down(4000 - n) == 0) }
        pub def spin(@A: Sort, g: (X: Sort) -> Held(X), n: Nat) -> {Held(A), Ripe} => spin(@A, g, n + 1);

        /std/print("ripe")
        "#;
    let told = error(source);
    assert!(
        told.starts_with("no value\n") && told.contains("makes two of its `Sort`s one"),
        "{told}"
    );

    let report = typecheck_within(20_000, source).expect_err("no value is found");
    assert!(
        report.starts_with("no value\n")
            && report.contains("this report ran out of its budget, and may leave something out"),
        "{report}"
    );
}

/// A value whose levels no assignment meets is none, and the next is tried: `h(ty(g))` fits `K(ty(g))` where `ty(h)` stands beside it only at a level below its own, and `b` fits it as it is, under either order of the two. Handed no `b` the loop has no value, and is told so, not that a type is held in itself.
#[test]
fn a_value_no_levels_are_found_for_is_none() {
    for (parameters, handed) in [
        ("b: K(ty(g)), h: (Y: Type) -> K(Y), ", "b, h, "),
        ("h: (Y: Type) -> K(Y), b: K(ty(g)), ", "h, b, "),
    ] {
        control(
            &fill!(
                r#"
                use /std/{Nat}

                def ty(@Z: Type, _z: Z) -> Type => Z;
                pub def spin(@F: (Type) -> Type, @K: (Type) -> Type, g: (X: Type) -> F(X), ${parameters}n: Nat) -> {F(ty(h)), K(ty(g))} =>
                    spin(@F, @K, g, ${handed}n + 1);

                /std/print("fits")
                "#,
                parameters,
                handed
            ),
            b"fits",
        )
        .refused(&[("b: K(ty(g)), ", ""), ("b, ", "")])
        .for_no_value("/spin");
    }
}

/// An arm is read before anything is searched for, so no budget goes on a value nobody wrote: `0` is the first number a search builds a `Ripe` of, and the proof it asks counts down from a hundred million. The arm's own is at `0` already.
#[test]
fn an_arm_is_read_before_a_value_is_searched_for() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        def down(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => down(k) end;
        struct Ripe: Type { n: Nat, @ok: Holds(down(100000000 - n) == 0) }
        pub def wait(n: Nat) -> Ripe => match n == 7 | true => Ripe { n = 100000000 } | false => wait(n + 1) end;

        /std/print("ripe")
        "#,
        b"ripe",
    );
}

/// The arm that answers `h` is a value of the loop whatever its parameters' order is, where a search of the scope would take `g(A)` first and decide the `Sort` that `spin` leaves to its caller.
#[test]
fn an_arm_answering_a_parameter_is_read_under_any_order_of_them() {
    for parameters in [
        "h: Held(A), g: (X: Type) -> Held(X)",
        "g: (X: Type) -> Held(X), h: Held(A)",
    ] {
        let handed = match parameters.starts_with("h") {
            true => "h, g",
            false => "g, h",
        };
        control(
            &fill!(
                r#"
                use /std/{Nat}
                use /std/Bool/{True}

                induct Held(A: Sort): pub Type | held(a: A) end
                pub def spin(@A: Sort, ${parameters}, n: Nat) -> Held(A) =>
                    match n < 100 | true => spin(@A, ${handed}, n + 1) | false => h end;

                /std/print("held")
                "#,
                parameters,
                handed
            ),
            b"held",
        );
    }
}

/// What follows a `!` is an arm of the loop: over a monad the caller chooses, `until` answers `Monad/pure` of a value it writes, which no search builds. An answer that names what the `!` binds is a value with one put for it, and one that needs its guard is none.
#[test]
fn what_follows_a_bang_is_an_arm() {
    let until = r#"
        use /std/{Nat}
        use /std/ops/{Monad}
        use /std/Bool/{Holds}

        struct Positive: Type { n: Nat, @ok: Holds(0 < n) }
        pub def until(@F: (Type) -> Type, use Monad(F), step: () -> F(Nat)) -> F(Positive) =>
            let n = step()!;
            match n == 7 | true => Monad/pure(Positive { n = 7 }) | false => until(step) end;

        /std/print("until")
        "#;
    control(until, b"until")
        .refused(&[("Monad/pure(Positive { n = 7 })", "until(step)")])
        .for_no_value("/until");
    control(
        &until.replace("Positive { n = 7 }", "Positive { n = n + 1 }"),
        b"until",
    )
    .refused(&[
        ("match n == 7", "match 0 < n"),
        ("Positive { n = n + 1 }", "Positive { n = n }"),
    ])
    .for_no_value("/until");
}

/// An answer that names what two `!` bind is a value with both around it, where what they bind has no value of its own: `A` is the caller's.
#[test]
fn an_answer_that_names_what_a_bang_binds_is_tried_with_it() {
    control(
        r#"
        use /std/{Nat}
        use /std/ops/{Monad}
        use /std/Bool/{Holds}

        struct Kept(A: Type): Type { one: A, other: A, n: Nat, @ok: Holds(0 < n) }
        pub def until(@F: (Type) -> Type, use Monad(F), @A: Type, step: () -> F(A), n: Nat) -> F(Kept(A)) =>
            match n == 7
            | true => let one = step()!; let other = step()!; Monad/pure(Kept { one = one, other = other, n = 7 })
            | false => until(step, n + 1)
            end;

        /std/print("until")
        "#,
        b"until",
    )
    .refused(&[("n = 7 })", "n = n })")])
    .for_no_value("/until");
}

/// A function handed to any other call is an argument of it, and answers what that call makes of it: `(_) => B` is no arm of `spin`, whose value is had of `Type` itself, so nothing holds `spin` to the level of its `B`, and `used` may hand it a type that names `g`. Written as an arm, `B` holds it so.
#[test]
fn a_function_handed_to_a_call_is_no_arm() {
    control(
        r#"
        use /std/{Nat}

        def ty(@Z: Type, _z: Z) -> Type => Z;
        def run(_f: (Nat) -> Type, t: Type) -> Type => t;
        pub def spin(B: Type, n: Nat) -> Type => run((_) => B, spin(B, n + 1));
        pub def used(g: (X: Type) -> Nat) -> Nat => g(spin(ty(g), 0));

        /std/print("used")
        "#,
        b"used",
    )
    .refused(&[(
        "run((_) => B, spin(B, n + 1))",
        "match n | 0 => run((_) => B, B) | _ + 1 => spin(B, n) end",
    )]);
}

/// An arm that answers a function is read into: the arms under its parameters are the loop's, which answers what they do once it is handed them all. Each is held to what any arm is, `n` as a `Positive` being none where `0 < n` alone says so.
#[test]
fn an_arm_that_answers_a_function_is_read_into() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        struct Positive: Type { n: Nat, @ok: Holds(0 < n) }
        pub def up(n: Nat) -> (Nat) -> Positive =>
            match n
            | 0 => (m) => match m == 7 | true => Positive { n = 7 } | false => up(1)(m + 1) end
            | k + 1 => up(k)
            end;

        /std/print("up")
        "#,
        b"up",
    )
    .refused(&[
        ("match m == 7", "match 0 < m"),
        ("Positive { n = 7 }", "Positive { n = m }"),
    ])
    .for_no_value("/up");
}

/// A block an arm answers is read as one, each of what it binds elaborated once: sixty bindings, each naming the one before it three times over a `match`, which put in place of their names would come to three to the sixtieth. The value names the last of them, so it states them all.
#[test]
fn what_an_arm_binds_is_elaborated_once() {
    let bindings = (1..=60)
        .map(|at| {
            fill!(
                "let s${at} = match s${before} < 10 | true => s${before} + 1 | false => s${before} + 2 end;\n",
                at,
                before = at - 1
            )
        })
        .collect::<String>();
    control(
        &fill!(
            r#"
            use /std/{Nat}
            use /std/Bool/{Holds}

            struct Kept: Type { n: Nat, m: Nat, @ok: Holds(0 < n) }
            pub def run(n: Nat, s0: Nat) -> Kept =>
                match n == 7
                | true =>
                    ${bindings}
                    Kept { n = 7, m = s60 }
                | false => run(n + 1, s0)
                end;

            /std/print("run")
            "#,
            bindings
        ),
        b"run",
    )
    .refused(&[("Kept { n = 7, m = s60 }", "Kept { n = s0, m = s60 }")]);
}

/// The carrier of an effect a value rests on outlives the block it was met in, so its type names nothing the block binds, nor do the parameters it is closed over: `act`'s is `(Key(k)) -> Io({})`, and `k` stands for `c + 1`, as where that is written.
#[test]
fn a_carrier_met_in_a_block_names_nothing_it_binds() {
    for taken in ["let k = c + 1; match g(k)", "match g(c + 1)"] {
        control(
            &fill!(
                r#"
                use /std/{Io, Nat}
                use /std/Bool/{Holds}

                struct Key(m: Nat): Type { at: Nat }
                induct Box(m: Nat): Type | box(act: (Key(m)) -> Io({})) end
                struct Kept: Type { n: Nat, @ok: Holds(0 < n), act: Io({}) }
                def loop(g: (m: Nat) -> Box(m), n: Nat, c: Nat) -> Kept =>
                    match n == 7
                    | true => ${taken} | box(act) => Kept { n = 7, act = act(Key { at = 0 }) } end
                    | false => loop(g, n + 1, c)
                    end;

                /std/print("kept")
                "#,
                taken
            ),
            b"kept",
        )
        .refused(&[(
            "Kept { n = 7, act = act(Key { at = 0 }) }",
            "loop(g, n + 2, c)",
        )])
        .for_no_value("/loop");
    }
}

/// An arm ends on what its block binds as on anything it answers: on a name, on a call of one, and past one that rests on the arm's guard, which is no value of the loop where the other arm shows one. Each is refused with a call of the loop where the value stood.
#[test]
fn an_arm_ends_on_what_its_block_binds() {
    for (body, shown, looping) in [
        (
            "match n == 7 | true => let seven = 7; let kept = Positive { n = seven }; kept | false => up(n + 1) end",
            "; kept |",
            "; up(n + 2) |",
        ),
        (
            "match n == 7 | true => let made = (k: Nat) => Positive { n = k + 1 }; made(n) | false => up(n + 1) end",
            "; made(n) |",
            "; up(n + 2) |",
        ),
        (
            "match 0 < n | true => let held = Positive { n = n }; held | false => match n == 0 | true => Positive { n = 7 } | false => up(n + 1) end end",
            "=> Positive { n = 7 } |",
            "=> up(n + 2) |",
        ),
    ] {
        control(
            &fill!(
                r#"
                use /std/{Nat}
                use /std/Bool/{Holds}

                struct Positive: Type { n: Nat, @ok: Holds(0 < n) }
                pub def up(n: Nat) -> Positive => ${body};

                /std/print("up")
                "#,
                body
            ),
            b"up",
        )
        .refused(&[(shown, looping)])
        .for_no_value("/up");
    }
}

/// The value of each member is elaborated once and stated once in another's, however many of the members between name it: thirty rules, each answering the two after it, whose values written out would come to a million.
#[test]
fn what_a_member_rests_on_is_stated_once() {
    let rules = (0..29)
        .map(|at| {
            fill!(
                "pub def r${at}(n: Nat) -> Tree => match n == 7 | true => Tree/node(r${one}(match n < 3 | true => 1 | false => 2 end), r${two}(n + 1)) | false => r00(n + 1) end;\n",
                at = format!("{at:02}"),
                one = format!("{:02}", at + 1),
                two = format!("{:02}", (at + 2).min(29))
            )
        })
        .collect::<String>();
    control(
        &fill!(
            r#"
            use /std/{Nat}
            use /std/Bool/{Holds}

            induct Tree: pub Type | leaf(n: Nat, @ok: Holds(0 < n)) | node(l: Tree, r: Tree) end
            ${rules}
            pub def r29(n: Nat) -> Tree => match n == 7 | true => Tree/leaf(7) | false => r00(n + 1) end;

            /std/print("rules")
            "#,
            rules
        ),
        b"rules",
    );
}

/// An index that computes with its constructor's arguments is read off the one asked, operand by operand, as an argument written `_` is: `x * 2` and `y` for the `a` and `b` of `a + b`, though a sum is one of many. It is computed first, so an argument it ignores is any value: `0`, and not the `z` that `pick(x, z, y)` hands it. A proof among them is read off as any argument is, where none would be found again. One that no arguments come to has no value.
#[test]
fn an_index_that_computes_is_read_off_the_one_asked() {
    for (source, edits) in [
        (
            "use /std/{Nat}\ninduct Split: (n: Nat) -> Type | at(a: Nat, b: Nat): (a + b) end\npub def spin(x: Nat, y: Nat) -> Split(x * 2 + y) => spin(x, y);\n/std/print(\"spin\")\n",
            &[("(a + b)", "(a + b + 1)")],
        ),
        (
            "use /std/{Nat, List}\ninduct Counted: (n: Nat) -> Type | of(xs: List(Nat)): (List/length(xs)) end\npub def spin(ys: List(Nat), k: Nat) -> Counted(List/length(ys)) => spin(ys, k);\n/std/print(\"spin\")\n",
            &[("(List/length(xs))", "(List/length(xs) + 1)")],
        ),
        (
            "use /std/{Nat}\ninduct Pair: (a: Nat, b: Nat) -> Type | pair(a: Nat, b: Nat): (a, a + b) end\npub def spin(x: Nat, y: Nat) -> Pair(x, x + y) => spin(x, y);\n/std/print(\"spin\")\n",
            &[("(a, a + b)", "(a, a + b + 1)")],
        ),
        (
            "use /std/{Nat}\nuse /std/Bool/{Holds}\ndef pick(a: Nat, _: Nat, c: Nat) -> Nat => a + c;\ninduct Three: (n: Nat) -> Type | at(a: Nat, b: Nat, c: Nat): (pick(a, b, c)) end\ndef middle(@n: Nat, t: Three(n)) -> Nat => match t | at(_, b, _) => b end;\nstruct Kept(x: Nat, y: Nat, z: Nat): Type { s: Three(pick(x, z, y)), @ok: Holds(middle(s) <= 0) }\npub def spin(x: Nat, y: Nat, z: Nat) -> Kept(x, y, z) => spin(x, y, z);\n/std/print(\"spin\")\n",
            &[("middle(s) <= 0", "middle(s) < 0")],
        ),
        (
            "use /std/{Nat, prove}\nuse /std/Bool/{Holds}\ndef size(n: Nat) -> Nat => match n | 0 => 1 | k + 1 => size(k) + 1 end;\ndef size_pos(n: Nat) -> Holds(0 < size(n)) => match n | 0 => prove() | _ + 1 => prove() end;\ninduct Over: (n: Nat, p: Holds(0 < n)) -> Type | at(n: Nat, p: Holds(0 < n)): (n, p) end\npub def spin(y: Nat, k: Nat) -> Over(size(y), size_pos(y)) => spin(y, k);\n/std/print(\"spin\")\n",
            &[(
                "at(n: Nat, p: Holds(0 < n))",
                "at(n: Nat, p: Holds(0 < n), q: Holds(n < 0))",
            )],
        ),
    ] {
        control(source, b"spin")
            .refused(edits)
            .for_no_value("/spin");
    }
}

/// What a parameter answers may come to a type only once it is applied: `At(A, n)` is a match on `n`, a pair at the `0` built for it. Where the pair stands at another number, nothing is read of it.
#[test]
fn a_part_is_read_of_an_answer_that_computes_on_its_argument() {
    for (source, edits) in [
        (
            "use /std/{Nat}\ndef At(A: Type, n: Nat) -> Type => match n | 0 => {A, Nat} | _ + 1 => Nat end;\npub def spin(@A: Type, give: (n: Nat) -> At(A, n), k: Nat) -> A => spin(give, k);\n/std/print(\"spin\")\n",
            &[(
                "0 => {A, Nat} | _ + 1 => Nat",
                "0 => Nat | _ + 1 => {A, Nat}",
            )],
        ),
        (
            "use /std/{Nat}\ndef At(A: Type, n: Nat) -> Type => match n == 0 | true => (Nat) -> {A, Nat} | false => Nat end;\npub def spin(@A: Type, give: (n: Nat) -> At(A, n), k: Nat) -> A => spin(give, k);\n/std/print(\"spin\")\n",
            &[(
                "true => (Nat) -> {A, Nat} | false => Nat",
                "true => Nat | false => (Nat) -> {A, Nat}",
            )],
        ),
        (
            "use /std/{Nat, Io}\ndef At(A: Type, n: Nat, _: Io(Nat)) -> Type => match n | 0 => {A, Nat} | _ + 1 => Nat end;\npub def spin(@A: Type, give: (act: Io(Nat)) -> (n: Nat, more: Io(Nat)) -> At(A, n, more), k: Nat) -> A => spin(give, k);\n/std/print(\"spin\")\n",
            &[(
                "0 => {A, Nat} | _ + 1 => Nat",
                "0 => Nat | _ + 1 => {A, Nat}",
            )],
        ),
        (
            "use /std/{Nat}\ndef At(A: Type, n: Nat) -> Type => match n | 0 => {A, Nat} | _ + 1 => Nat end;\npub def spin(@A: Type, give: (n: Nat) -> {Nat, (m: Nat) -> At(A, n + m)}, k: Nat) -> A => spin(give, k);\n/std/print(\"spin\")\n",
            &[(
                "0 => {A, Nat} | _ + 1 => Nat",
                "0 => Nat | _ + 1 => {A, Nat}",
            )],
        ),
    ] {
        control(source, b"spin")
            .refused(edits)
            .for_no_value("/spin");
    }
}

/// An argument nothing determines is told as one, and no value is looked for: a search would give it a value nobody wrote, and accept the first of these, `Any()` read as `Any(@k)`. One stands in what a loop answers and one in its body.
#[test]
fn an_argument_left_open_is_no_search_s_to_fill() {
    for (source, given) in [
        (
            "use /std/{Nat}\ninduct Sing: (n: Nat) -> Type | at(n: Nat): (n) end\ndef Any(@n: Nat) -> Type => Sing(n);\npub def spin(k: Nat) -> Any() => spin(k);\n/std/print(\"spin\")\n",
            ("Any() =>", "Any(@k) =>"),
        ),
        (
            "use /std/{Nat}\nuse /std/Bool/{Holds}\ndef same(@n: Nat, k: Nat) -> Nat => k + n * 0;\nstruct Positive: Type { n: Nat, @ok: Holds(0 < n) }\npub def spin(k: Nat) -> Positive => match k == 3 | true => Positive { n = 7 } | false => spin(same(k)) end;\n/std/print(\"spin\")\n",
            ("same(k)", "same(@1, k)"),
        ),
    ] {
        let report = error(source);
        assert!(report.contains("was not inferred"), "{report}");
        assert!(!report.contains("no value"), "{report}");

        let (left_open, written) = given;
        assert_eq!(run(&source.replace(left_open, written)), b"spin");
    }
}

/// A field that names an effect before it is built at the action that stands for it, closed over what it is met under. Where that field asks a number below `0` as well, it has no value.
#[test]
fn a_field_that_names_an_action_is_built_at_it() {
    for (source, edits) in [
        (
            "use /std/{Nat, Io}\nuse /std/Bool/{Holds}\ninduct Ran: (act: Io(Nat)) -> Type | ran(act: Io(Nat), n: Nat, @ok: Holds(n <= 0)): (act) end\nstruct Log: Type { act: Io(Nat), seen: Ran(act) }\npub def spin(n: Nat) -> Log => spin(n);\n/std/print(\"spin\")\n",
            &[("Holds(n <= 0)", "Holds(n < 0)")],
        ),
        (
            "use /std/{Nat, Io}\nuse /std/Bool/{Holds}\ninduct Ran: (act: Io(Nat)) -> Type | ran(act: Io(Nat), n: Nat, @ok: Holds(n <= 0)): (act) end\nstruct Log: Type { act: (Nat) -> Io(Nat), seen: Ran(act(0)), again: Ran(act(1)) }\npub def spin(n: Nat) -> Log => spin(n);\n/std/print(\"spin\")\n",
            &[("Holds(n <= 0)", "Holds(n < 0)")],
        ),
    ] {
        control(source, b"spin")
            .refused(edits)
            .for_no_value("/spin");
    }
}

// An arm's answer that uses what the arm binds is a value with a value of its type put for each: `0` for the `v` of `some(v)`, `0` and `[]` for a list's head and tail, and for an action one that stands for any. One that holds of `v` only under a guard is none, `0` not meeting it, and neither is one whose binder has no value to put, an `a: A` of a type the caller chooses.
#[test]
fn what_an_arm_binds_is_given_a_value() {
    for (source, prints, edits, at) in [
        (
            "use /std/{Nat, Option}\nuse /std/Bool/{Holds}\nstruct Positive: Type { n: Nat, @ok: Holds(0 < n) }\npub def first(f: (Nat) -> Option(Nat), n: Nat) -> Positive =>\n    match f(n) | some(v) => Positive { n = v + 1 } | none() => first(f, n + 1) end;\n/std/print(\"first\")\n",
            "first",
            vec![(
                "Positive { n = v + 1 }",
                "match 0 < v | true => Positive { n = v } | false => first(f, n + 1) end",
            )],
            "/first",
        ),
        (
            "use /std/{Nat, List}\nuse /std/Bool/{Holds}\nstruct Positive: Type { n: Nat, @ok: Holds(0 < n) }\npub def head(f: (Nat) -> List(Nat), n: Nat) -> Positive =>\n    match f(n) | [x, ..xs] => Positive { n = x + List/length(xs) + 1 } | [] => head(f, n + 1) end;\n/std/print(\"head\")\n",
            "head",
            vec![("Positive { n = x + List/length(xs) + 1 }", "head(f, x)")],
            "/head",
        ),
        (
            "use /std/{Nat, Option, Io}\nuse /std/Bool/{Holds}\nstruct Act: Type { run: Io({}), n: Nat, @ok: Holds(0 < n) }\npub def act(f: (Nat) -> Option(Io({})), n: Nat) -> Act =>\n    match f(n) | some(run) => Act { run = run, n = 7 } | none() => act(f, n + 1) end;\n/std/print(\"act\")\n",
            "act",
            vec![(
                "Act { run = run, n = 7 }",
                "Act { run = run, n = act(f, 7).n }",
            )],
            "/act",
        ),
        (
            "use /std/{Nat, Option}\npub def gen(@A: Type, f: (Nat) -> Option(A), n: Nat) -> Option(A) =>\n    match f(n) | some(a) => Option/some(a) | none() => gen(f, n + 1) end;\n/std/print(\"gen\")\n",
            "gen",
            vec![
                ("n: Nat) -> Option(A)", "n: Nat) -> A"),
                ("Option/some(a)", "a"),
            ],
            "/gen",
        ),
    ] {
        control(source, prints.as_bytes())
            .refused(&edits)
            .for_no_value(at);
    }
}
