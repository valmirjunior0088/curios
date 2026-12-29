//! What a premise and a witness's declaration may be: a premise resolved recursively or through a constant's edge, and refused where it is no smaller than its head, at a proposition, or at a concept nothing mentions; a witness's head computed, keyed under a binder or applying no concept.

use {crate::test_support::*, curios_common::fill};

// A premised witness: `Show(List(A))`'s needs a `Show(A)` to show its elements. The resolver instantiates its telescope — `@A := ?B` with premise goal `Show(?B)` — unifies `Show(List(?B)) ≡ Show(List(Nat))` to solve `?B := Nat`, then resolves the premise to the `Show(Nat)` witness.
#[test]
fn premised_witness_resolves_recursively() {
    let source = r#"
        use /std/{Nat, Str, List}
        pub concept Show(A : Type) : pub Type {
            show(A) -> Str
        }
        satisfy Show(Nat) {
            show(n) => Nat/to_str(n)
        }
        satisfy (@A : Type, use Show(A)) -> Show(List(A)) {
            show(l) =>
                List/fold(l, "[", (x, acc) => Str/concat(acc, Show/show(x)))
        }
        def l : List(Nat) = [1, 2, 3];
        /std/print(Show/show(l))
        "#;

    assert_eq!(run(source), b"[123");
}

// A witness is known by its key before anything elaborates, so its signature spells it: a head that only computation reaches is refused where the witness is declared, with the key it would have registered under and what to write.
#[test]
fn a_witness_whose_head_is_computed_is_refused_at_its_declaration() {
    let source = r#"
        use /std/{Nat, Bool, Show, Str}
        def Chosen(flag: Bool) -> Type => match flag | true => Nat | false => Bool end;
        satisfy Show(Chosen(true)) { show(n) => "chosen" }
        /std/print("no")
        "#;

    let report = error(source);
    assert!(
        report.contains(
            "this witness of `Show` is for the head `Nat`\n│  its signature does not spell that head"
        ),
        "expected the refusal to name the key the signature computes:\n{report}"
    );
    assert!(
        report.contains("write `Nat` where the signature computes it"),
        "expected the way out:\n{report}"
    );
}

// A definition applied under a function's binder is not read through, so the head it names is the definition itself, which keys no declared type: the witness is refused as unkeyable, not as one keyed at the definition with advice to write what is already written. A name bound to the type former is a definition alike.
#[test]
fn a_witness_keyed_through_a_definition_under_its_binder_cannot_be_keyed() {
    for through in [
        "def through(S: Type, A: Type) -> Type => Box(S, A);",
        "def through : (Type, Type) -> Type = Box;",
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Str}
            induct Box(S: Type, A: Type): Type | box(A) end
            concept Tag(F: (Type) -> Type): Type { name: Nat }
            ${through}
            satisfy (@S: Type) -> Tag((A: Type) => through(S, A)) { name = 1 }
            /std/print("no")
            "#,
            through,
        );

        let report = error(&source);
        assert!(
            report.contains("unkeyed witness"),
            "expected the unkeyable report:\n{report}"
        );
        assert!(
            !report.contains("keyed at `through") && !report.contains("write `through"),
            "expected no key at the definition:\n{report}"
        );
    }
}

// A premise may name a constant beside a binder, `Lift(Io, M)` under a head `Lift(Io, (A) => Try(M, E, A))`: it is strictly smaller than the head, so resolution through it still decreases. The transformer's `Io` edge is then written once for every base, and here it resolves at base `Io` through the prelude's identity edge, `Lift(Io, Io)`.
#[test]
fn a_premise_naming_a_constant_beside_a_binder_resolves_through_the_constant_edge() {
    let source = r#"
        use /std/{Result, Io, Nat, Str, print}
        use /std/ops/{Monad}
        use /std/ops/Monad/{Lift}
        pub struct Try(M: (Type) -> Type, E: Type, A: Type): Type { M(Result(E, A)) }
        def pure(@M: (Type) -> Type, @E: Type, @A: Type, use Monad(M), a: A) -> Try(M, E, A) =>
            Try { Monad/pure(Result/success(a)) };
        def bind(@M: (Type) -> Type, @E: Type, @A: Type, @B: Type, use Monad(M), m: Try(M, E, A), f: (A) -> Try(M, E, B)) -> Try(M, E, B) =>
            Try { Monad/bind(m.0, (r: Result(E, A)) => match r | success(a) => f(a).0 | failure(e) => Monad/pure(Result/failure(e)) end) };
        satisfy (@M: (Type) -> Type, @E: Type, use Monad(M)) -> Monad((A: Type) => Try(M, E, A)) {
            pure(@A, a) => pure(a),
            bind(@A, @B, m, f) => bind(m, f),
        }
        satisfy (@M: (Type) -> Type, @E: Type, use Monad(M), use Lift(Io, M)) -> Lift(Io, (A: Type) => Try(M, E, A)) {
            lift(@A, m) => Try { Monad/bind(Lift/lift(m), (a: A) => Monad/pure(Result/success(a))) },
        }
        def body() -> Try(Io, Nat, Nat) =>
            let _ = print("a")!;
            let _ = Io/yield()!;
            let _ = print("b")!;
            pure(3);
        def program() -> Io({}) =>
            let r = body().0!;
            match r
            | success(n) => print(Nat/to_str(n))
            | failure(_) => print("failed")
            end;
        program()
        "#;

    assert_eq!(run(source), b"ab3");
}

// A premise no smaller than the head would let resolution recurse into an equal goal forever, so it is refused where it is declared.
#[test]
fn a_premise_no_smaller_than_its_head_is_refused() {
    let source = r#"
        use /std/{Nat, Str, List}
        pub concept Show(A : Type) : pub Type {
            show(A) -> Str
        }
        satisfy (@A: Type, use Show(List(A))) -> Show(List(A)) {
            show(l) => Show/show(l)
        }
        /std/print("unreached")
        "#;

    let message = error(source);
    assert!(
        message.contains("non-regular premise"),
        "expected the premise refusal, got: {message}"
    );
}

// A premise is weighed as it reduces: one written through a definition that comes to more than the head is refused as the same premise written out is, where the search it would start has no end, and one that is written in more nodes than the head and comes to fewer is taken as the type it stands for.
#[test]
fn a_premise_written_through_a_definition_is_weighed_as_it_reduces() {
    let grows = |definition: &str, premise: &str, closing: &str| {
        fill!(
            r#"
            use /std/{Nat, List, Option, print}
            concept Grows(A: Type): Type { size(A) -> Nat }
            ${definition}
            satisfy Grows(Nat) { size = (_) => 0 }
            satisfy (@A: Type, use Grows(A)) -> Grows(Option(A)) { size = (_) => 1 }
            satisfy (@A: Type, use Grows(${premise})) -> Grows(List(Option(Option(Option(A))))) { size = (_) => 2 }
            ${closing}
            "#,
            definition,
            premise,
            closing,
        )
    };

    let message = error(&grows(
        "def Wider(A: Type) -> Type => List(Option(Option(Option(Option(A)))));",
        "Wider(A)",
        r#"print("unreached")"#,
    ));
    assert!(
        message.contains("non-regular premise"),
        "expected the premise refusal, got: {message}"
    );

    let answered = run(&grows(
        "def First(A: Type, B: Type, C: Type) -> Type => Option(A);",
        "First(A, Nat, Nat)",
        "def x: List(Option(Option(Option(Nat)))) = [];
            print(Nat/to_str(Grows/size(x)))",
    ));
    assert_eq!(answered, b"2");
}

// The head is weighed as it reduces too: written through a definition that makes it look larger than the premise, it is refused as the head written out is.
#[test]
fn a_head_written_through_a_definition_is_weighed_as_it_reduces() {
    let source = r#"
        use /std/{Nat, List, Option}
        concept Grows(A: Type): Type { size(A) -> Nat }
        def Same(A: Type) -> Type => A;
        satisfy (@A: Type, use Grows(List(Option(A)))) -> Grows(List(Same(Same(Same(A))))) { size = (_) => 1 }
        /std/print("unreached")
        "#;

    let message = error(source);
    assert!(
        message.contains("non-regular premise"),
        "expected the premise refusal, got: {message}"
    );
}

// What a call over a witness's own parameter comes to is known only where the witness is used, so a premise holding one has no size where the witness is declared and is refused there.
#[test]
fn a_call_over_a_witnesss_parameter_is_refused_in_a_premise() {
    let source = r#"
        use /std/{Nat, List}
        concept Grows(A: Type): Type { size(A) -> Nat }
        def twice(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => twice(k) + 2 end;
        satisfy (@n: Nat, use Grows(List/Sized(Nat, twice(n)))) -> Grows(List(List/Sized(Nat, n))) { size = (_) => 1 }
        /std/print("unreached")
        "#;

    let message = error(source);
    assert!(
        message.contains("unweighed premise")
            && message.contains("premise: `Grows(List/Sized(Nat, twice(n)))`"),
        "expected the premise unweighed, got: {message}"
    );
}

// A head past a number is a witness of what is past it: nothing of a head is refused, so a concept holds of the vectors that are not empty, found at a length of three and at none.
#[test]
fn a_head_at_a_successor_is_a_witness_of_what_is_past_zero() {
    let first = |length: &str| {
        fill!(
            r#"
            use /std/{Nat, List, Show, Str, print}
            concept First(V: Type): Type { told(V) -> Str }
            satisfy (@A: Type, @n: Nat, use Show(A)) -> First(List/Sized(A, n + 1)) { told = (_) => "some" }
            def asked(v: List/Sized(Nat, ${length})) -> Str => First/told(v);
            print("read")
            "#,
            length,
        )
    };

    assert_eq!(run(&first("3")), b"read");
    let message = error(&first("0"));
    assert!(
        message.contains("no witness"),
        "expected no witness at the empty vector, got: {message}"
    );
}

// A successor over a parameter is one node where the parameter is a literal, so the head counts it as that and no more: counted as it is written, two of them would let a premise through that is no smaller at any use, and the search it starts has no end.
#[test]
fn a_successor_in_a_head_weighs_the_least_it_comes_to() {
    let source = r#"
        use /std/{Nat, List}
        concept Grows(A: Type): Type { size(A) -> Nat }
        struct Three(X: Type, Y: Type, Z: Type): Type { x: X, y: Y, z: Z }
        satisfy (@n: Nat, @m: Nat, @B: Type, use Grows(Three(List/Sized(Nat, 9), List/Sized(Nat, 9), List(B))))
            -> Grows(Three(List/Sized(Nat, n + 1), List/Sized(Nat, m + 1), B)) { size = (_) => 1 }
        /std/print("unreached")
        "#;

    let message = error(source);
    assert!(
        message.contains("non-regular premise"),
        "expected the premise refusal, got: {message}"
    );
}

// Resolution answers a `use` slot with a concept's witness and nothing else, so a `use` parameter at any other type is refused where it is declared rather than at every call that omits it. A proof was most likely meant to be discharged, which an implicit parameter does, and the refusal says so.
#[test]
fn a_use_parameter_at_a_proposition_is_refused_where_it_is_declared() {
    let report = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        def f(n: Nat, use Holds(n < 10)) -> Nat => n;
        def g: Nat = f(3);
        /std/print("unreachable")
        "#,
    );
    assert!(
        report.contains("the type of a `use` parameter is a concept application")
            && report.contains("found: `Holds(n < 10)`")
            && report.contains("write `@` in place of `use`")
            && !report.contains("no witness"),
        "unexpected report:\n{report}"
    );
}

// A witness telescope is a signature like any other, so its premises meet the same rule.
#[test]
fn a_witness_premise_at_a_proposition_is_refused() {
    let report = error(
        r#"
        use /std/{Nat, Show}
        use /std/Bool/{Holds}
        struct Foo: Type { Nat }
        satisfy (@A: Type, use Holds(0 < 1)) -> Show(Foo) {
            show(_x) => "foo"
        }
        /std/print("unreachable")
        "#,
    );
    assert!(
        report.contains("the type of a `use` parameter is a concept application")
            && report.contains("found: `Holds(0 < 1)`"),
        "unexpected report:\n{report}"
    );
}

// A lambda's `use` member states no type, so one that no expected function type states is refused by that rule, where an unannotated plain binder is asked for its annotation.
#[test]
fn an_inferred_lambda_has_no_use_member() {
    let report = error(
        r#"
        use /std/{Nat}
        let g = (use _, n: Nat) => n;
        /std/print("unreachable")
        "#,
    );
    assert!(
        report.contains("this lambda writes `use _` and nothing states the member")
            && !report.contains("annotate the parameter"),
        "unexpected report:\n{report}"
    );
}

// The rule judges what the type reduces to, so an alias of a concept application is one.
#[test]
fn a_use_parameter_through_an_alias_of_a_concept_application_resolves() {
    let source = r#"
        use /std/{Nat, Show, Str}
        def ShowNat: Type = Show(Nat);
        def f(use ShowNat, n: Nat) -> Str => Show/show(n);
        /std/print(f(3))
        "#;

    assert_eq!(run(source), b"3");
}

// An `@` parameter is filled by unification and a `use` parameter by resolution, so an `@` parameter at a concept's type that no later type mentions has nothing to fill it: refused where it is declared, with the mark that would. One a later type mentions is determined by that type and stays.
#[test]
fn an_implicit_parameter_at_a_concept_nothing_mentions_is_refused_where_it_is_declared() {
    let report = error(
        r#"
        use /std/{Nat, Str, Show}
        def shown(@A: Type, @s: Show(A), x: A) -> Str => "x";
        /std/print("unreachable")
        "#,
    );
    assert!(
        report.contains("no later type mentions this `@` parameter, so nothing fills it")
            && report.contains("found: `Show(A)`")
            && report.contains("write `use` in place of `@`"),
        "unexpected report:\n{report}"
    );

    let determined = r#"
        use /std/{Nat, Bool, Str, print}
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        pub struct Slot(K: Type, use Key(K), V: Type): pub Type {
            key: K,
            value: V
        }
        def under(@K: Type, @from: Key(K), @V: Type, at: Slot(K, use from, V), key: K) -> Bool =>
            Key/same(@_, use from, at.key, key);
        def never: Key(Nat) = Key { same(a, b) => false };
        def bare: Slot(Nat, use never, Str) = Slot { key = 2, value = "two" };
        print(Bool/to_str(under(bare, 2)))
        "#;

    assert_eq!(run(determined), b"false");
}

// An operator is the projection of the witness its operands resolve, the carrier's table entry only where no premise answers first: under a local `use Eql(Nat)`, `x == x` is the premise's comparison, which no reduction decides, and a guard on it is no fact the bound search reads, since the premise's `eql` need not be `Nat`'s.
#[test]
fn an_operator_under_a_local_premise_decides_nothing_the_carriers_witness_would() {
    let reduced = r#"
        use /std/{Nat}
        use /std/ops/{Eql}
        use /std/Bool/{True, Holds}
        def _under(use Eql(Nat), x: Nat) -> Holds(x == x) => True/qed();
        /std/print("")
        "#;
    let report = error(reduced);
    assert!(
        report.contains("type mismatch\n│  inferred: `True`\n│  expected: `Holds(x == x)`"),
        "{report}"
    );

    let guarded = r#"
        use /std/{Nat, List}
        use /std/ops/{Eql}
        def _under(use Eql(Nat), x: Nat, y: Nat) -> Nat =>
            match x == y | true => List/get([1], y - x) | false => 0 end;
        /std/print("")
        "#;
    let report = error(guarded);
    assert!(
        report.contains("nothing discharged `/std/Bool/Holds(y - x < List/length(@Nat, [1]))`")
            && report.contains("not read: a guard, `x == y`"),
        "{report}"
    );
}

// A goal waits for a premise in scope it cannot be compared with yet, and asks nothing after it: `Key(Pick(b))` is stuck on `b` where `after`'s lambda is read, since `at` gives `b` after it, and is `Key(Nat)` where `before`'s is. Either lambda reads the dictionary it is handed, whether a witness is registered at the key or none is.
#[test]
fn a_goal_waits_for_a_premise_in_scope_that_a_later_argument_decides() {
    for registered in ["satisfy Key(Nat) { same(a, b) => a == b }", ""] {
        let source = fill!(
            r#"
            use /std/{Nat, Bool, Str, print}
            pub concept Key(K: Type): pub Type {
                same(K, K) -> Bool
            }
            ${registered}
            def never: Key(Nat) = Key { same(a, b) => false };
            def empty: Key(Str) = Key { same(a, b) => false };
            def Pick(b: Bool) -> Type => match b | true => Nat | false => Str end;
            def given(b: Bool) -> Key(Pick(b)) => match b | true => never | false => empty end;
            induct Flag: (Bool) -> Type | flag(b: Bool): (b) end
            def before(@b: Bool, at: Flag(b), body: (use Key(Pick(b))) -> Bool) -> Bool =>
                body(use given(b));
            def after(@b: Bool, body: (use Key(Pick(b))) -> Bool, at: Flag(b)) -> Bool =>
                body(use given(b));
            def two: Nat = 2;
            print(Str/join([
                Bool/to_str(before(Flag/flag(true), (use _) => Key/same(two, two))),
                Bool/to_str(after((use _) => Key/same(two, two), Flag/flag(true))),
            ], " "))
            "#,
            registered
        );

        assert_eq!(run(&source), b"false false", "`{registered}`");
    }
}

// What a call's goal leaves open is its arguments' to say before it is a premise's to give: `told`'s `T` is what its list holds, `Nat` under a premise at the list of the caller's own type, though the premise stands first and matches. A list of the caller's own runs under the premise, and so does a call nothing but the premise says a type for.
#[test]
fn a_call_takes_what_its_arguments_say_before_what_a_premise_in_scope_would_give() {
    let source = |call: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, print}
            concept Named(A: Type): pub Type { name: Nat }
            satisfy Named(Nat) { name = 1 }
            satisfy Named(Bool) { name = 2 }
            satisfy (@A: Type, use Named(A)) -> Named(List(A)) { name = Named/name(@A) * 10 }
            def told(@T: Type, use Named(List(T)), _xs: List(T)) -> Nat => Named/name(@List(T));
            def alone(@T: Type, use Named(List(T))) -> Nat => Named/name(@List(T));
            def under(@A: Type, use Named(List(A)), ns: List(Nat), own: List(A)) -> Nat => ${call};
            def other: Named(List(Bool)) = Named { name = 70 };
            print(Nat/to_str(under(@_, use other, [3], [true])))
            "#,
            call
        )
    };

    for (call, name) in [
        ("told(ns)", b"10"),
        ("told(own)", b"70"),
        ("alone()", b"70"),
    ] {
        assert_eq!(run(&source(call)), name, "{call}");
    }

    // An argument ahead of the premise says some of the type, and one after it the rest.
    let parted = |call: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, print}
            concept Named(A: Type): pub Type { name: Nat }
            satisfy (@A: Type) -> Named(List(A)) { name = 1 }
            def told(@T: Type, _one: T, use Named(List(T)), _two: T) -> Nat => Named/name(@List(T));
            def under(@A: Type, use Named(List(List(A))), ns: List(Nat)) -> Nat => ${call};
            def other: Named(List(List(Bool))) = Named { name = 7 };
            print(Nat/to_str(under(@_, use other, [3])))
            "#,
            call
        )
    };
    for call in ["told([], ns)", "told(ns, [])"] {
        assert_eq!(run(&parted(call)), b"1", "{call}");
    }
}

// What a call would only choose comes after what a premise in scope answers, so each call here runs under the premise it is handed: a lambda is read at the type the premise gives its parameter, one it annotates with a type that leaves an argument out among them, by its former or by an alias; the numbers in a match's arms are the `Int`s of the premise's list and take no default; `n` is the premise's `2`, though `small(n)` against `small(3)` would have it `3`; and of two slots, the one the result's type names waits for its turn, behind the one nothing names.
#[test]
fn a_premise_answers_ahead_of_what_a_call_would_only_choose() {
    for program in [
        r#"
        def first(@T: Type, use Named(List(T)), _read: (List(T)) -> Nat) -> Nat => Named/name(@List(T));
        def under(use Named(List({Bool, Nat}))) -> Nat =>
            first((xs) => match xs | [] => 0 | [p, .._] => p.1 end);
        def other: Named(List({Bool, Nat})) = Named { name = 2 };
        print(Nat/to_str(under(use other)))
        "#,
        r#"
        struct Run(@A: Type): pub Type { items: List(A) }
        def first(@T: Type, use Named(List(T)), _read: (Run(@T)) -> Nat) -> Nat => Named/name(@List(T));
        def under(use Named(List({Bool, Nat}))) -> Nat =>
            first((xs: Run()) => match xs.items | [] => 0 | [p, .._] => p.1 end);
        def other: Named(List({Bool, Nat})) = Named { name = 2 };
        print(Nat/to_str(under(use other)))
        "#,
        r#"
        struct Run(@A: Type): pub Type { items: List(A) }
        def Kept(@A: Type) -> Type => Run(@A);
        def first(@T: Type, use Named(List(T)), _read: (Run(@T)) -> Nat) -> Nat => Named/name(@List(T));
        def under(use Named(List({Bool, Nat}))) -> Nat =>
            first((xs: Kept()) => match xs.items | [] => 0 | [p, .._] => p.1 end);
        def other: Named(List({Bool, Nat})) = Named { name = 2 };
        print(Nat/to_str(under(use other)))
        "#,
        r#"
        def told(@T: Type, use Named(List(T)), _xs: List(T)) -> Nat => Named/name(@List(T));
        def under(use Named(List(Int)), b: Bool) -> Nat =>
            told(match b | true => [1] | false => [2] end);
        def other: Named(List(Int)) = Named { name = 2 };
        print(Nat/to_str(under(use other, true)))
        "#,
        r#"
        struct Vec(n: Nat): pub Type { size: Nat }
        struct Box(b: Bool): pub Type { size: Nat }
        satisfy (@n: Nat) -> Named(Vec(n)) { name = 1 }
        def small(n: Nat) -> Bool => match n | 0 => true | _ + 1 => false end;
        def told(@n: Nat, use Named(Vec(n)), _b: Box(small(n))) -> Nat => Named/name(@Vec(n));
        def under(use Named(Vec(2)), b: Box(small(3))) -> Nat => told(b);
        def other: Named(Vec(2)) = Named { name = 2 };
        print(Nat/to_str(under(use other, Box { size = 0 })))
        "#,
        r#"
        concept Kept(A: Type): pub Type { kept: Nat }
        satisfy (@A: Type) -> Kept(List(A)) { kept = 1 }
        struct Slot(K: Type, use Kept(K)): pub Type { n: Nat }
        def both(@T: Type, use Kept(List(T)), use Named(List(T))) -> Slot(List(T)) =>
            Slot { n = Named/name(@List(T)) };
        def under(@A: Type, @B: Type, use Kept(List(A)), use Named(List(B))) -> Nat => both().n;
        def kept: Kept(List(Nat)) = Kept { kept = 3 };
        def other: Named(List(Bool)) = Named { name = 2 };
        print(Nat/to_str(under(@_, @_, use kept, use other)))
        "#,
    ] {
        let source = format!(
            r#"
        use /std/{{Nat, Int, Bool, List, print}}
        concept Named(A: Type): pub Type {{ name: Nat }}
        satisfy (@A: Type) -> Named(List(A)) {{ name = 1 }}
        {program}"#
        );
        assert_eq!(run(&source), b"2", "{program}");
    }
}

fn told_under(body: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Int, Bool, Byte, List, print}
        use /std/ops/{Number}
        concept Named(A: Type): pub Type { name: Nat }
        satisfy (@A: Type) -> Named(List(A)) { name = 1 }
        concept Kept(A: Type): pub Type { use Named(List(A)), kept: Nat }
        satisfy Kept(Bool) { kept = 0 }
        def told(@T: Type, use Named(List(T)), _xs: List(T)) -> Nat => Named/name(@List(T));
        def bools: Named(List(Bool)) = Named { name = 2 };
        def ints: Named(List(Int)) = Named { name = 3 };
        def bytes: Named(List(Byte)) = Named { name = 4 };
        def nats: Named(List(Nat)) = Named { name = 5 };
        def pairs: Named(List({Int, Bool})) = Named { name = 6 };
        ${body}
        "#,
        body
    )
}

// A literal that waits for its type says what it cannot be: `1` is no `A`, and neither is a character nor a tuple. So the premise that would make it one is passed over, a superclass as the premise itself, and the next premise that fits answers, or the witness registered.
#[test]
fn a_premise_that_gives_a_literal_a_type_it_cannot_be_is_passed_over() {
    for (under, call, printed) in [
        (
            "def under(@A: Type, use Named(List(A))) -> Nat => told([1, 2]);",
            "under(@Bool, use bools)",
            b"1",
        ),
        (
            "def under(@A: Type, use Named(List(A))) -> Nat => told(['a']);",
            "under(@Bool, use bools)",
            b"1",
        ),
        (
            "def under(@A: Type, use Named(List(A))) -> Nat => told([(1, 2)]);",
            "under(@Bool, use bools)",
            b"1",
        ),
        (
            "def under(use Named(List(Nat))) -> Nat => told([-1]);",
            "under(use nats)",
            b"1",
        ),
        (
            "def under(@A: Type, use Kept(A)) -> Nat => told([1]);",
            "under(@Bool)",
            b"1",
        ),
        (
            "def under(@A: Type, use Named(List(Int)), use Named(List(A))) -> Nat => told([1]);",
            "under(@Bool, use ints, use bools)",
            b"3",
        ),
    ] {
        let source = told_under(&format!("{under}\nprint(Nat/to_str({call}))"));
        assert_eq!(run(&source), printed, "{under}");
    }
}

// A literal that may be of the type a premise gives leaves the premise its answer, and takes that type for its default's: a number at an `Int`, at a parameter under `Number`, at a type that computes to one, and at a parameter an arm shows to be `Nat`, a character at a `Byte`, a tuple of the premise's fields. A number past the type's range is refused for its value and moves the call to no other dictionary.
#[test]
fn a_premise_that_gives_a_literal_a_type_it_may_be_answers() {
    for (under, call, printed) in [
        (
            "def under(use Named(List(Int))) -> Nat => told([1]);",
            "under(use ints)",
            b"3",
        ),
        (
            "def under(use Named(List(Byte))) -> Nat => told(['a']);",
            "under(use bytes)",
            b"4",
        ),
        (
            "def within(@A: Type, use Number(A), use Named(List(A))) -> Nat => told([1]);
            def under(use Named(List(Nat))) -> Nat => within(@Nat);",
            "under(use nats)",
            b"5",
        ),
        (
            "def under(@A: Type, use Named(List(A)), same: /std/Eq()(A, Nat)) -> Nat => match same | refl() => told([1]) end;",
            "under(@Nat, use nats, /std/Eq/refl())",
            b"5",
        ),
        (
            "def Pick(b: Bool) -> Type => match b | true => Nat | false => Bool end;
            def under(use Named(List(Pick(true)))) -> Nat => told([1]);",
            "under(use nats)",
            b"5",
        ),
        (
            "def under(use Named(List({Int, Bool}))) -> Nat => told([(1, true)]);",
            "under(use pairs)",
            b"6",
        ),
    ] {
        let source = told_under(&format!("{under}\nprint(Nat/to_str({call}))"));
        assert_eq!(run(&source), printed, "{under}");
    }

    let report = error(&told_under(
        "def under(use Named(List(Byte))) -> Nat => told([300]);\nprint(Nat/to_str(under(use bytes)))",
    ));
    assert!(report.contains("literal out of range"), "{report}");
}

// A method and an operator ask for their dictionary as any call does: under premises at a list of the caller's own type, the caller's list is read by the premises and a list of numbers by the witnesses registered.
#[test]
fn a_method_and_an_operator_over_numbers_pass_over_a_premise_at_another_type() {
    let source = r#"
        use /std/{Nat, Bool, Str, List, Show, print}
        use /std/ops/{Eql}
        def both(@A: Type, use Show(List(A)), use Eql(List(A)), xs: List(A)) -> Str =>
            Str/join([
                Show/show(xs),
                Show/show([1, 2]),
                Bool/to_str(xs == xs),
                Bool/to_str([1] == [1]),
            ], " ");
        def shown: Show(List(Bool)) = Show { show(_) => "own" };
        def never: Eql(List(Bool)) = Eql { eql(_, _) => false };
        print(both(@_, use shown, use never, [true]))
        "#;

    assert_eq!(run(source), b"own [1, 2] false true");
}

// What a call gives a function it leaves open is read where the argument that gives it stands: in the arm, `H` is `List` and `make(H)` a `List(Nat)`, so the premise at `List` agrees with it, whether the slot stands before that argument or after.
#[test]
fn a_premise_is_held_to_what_an_arm_gives_where_the_arm_stands() {
    let source = |call: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq, List, Option, print}
            concept Mon(F: (Type) -> Type): pub Type { name: Nat }
            def before(@G: (Type) -> Type, @B: Type, use Mon((X: Type) => Option(G(X))), _g: G(B)) -> Nat => 0;
            def after(@G: (Type) -> Type, @B: Type, _g: G(B), use Mon((X: Type) => Option(G(X)))) -> Nat => 0;
            def _under(
                @H: (Type) -> Type,
                e: Eq(@((Type) -> Type))(H, (X: Type) => List(X)),
                use Mon((X: Type) => Option(List(X))),
                make: (F: (Type) -> Type) -> F(Nat),
            ) -> Nat => ${call};
            print("ok")
            "#,
            call
        )
    };

    for call in [
        "before(match e | refl() => make(H) end)",
        "after(match e | refl() => make(H) end)",
        "before(make((X: Type) => List(X)))",
        "after(make((X: Type) => List(X)))",
    ] {
        assert_eq!(run(&source(call)), b"ok", "{call}");
    }
}

/// A premise in scope answers ahead of what a call would only choose, and an annotation is no choice: a lambda that waits for one parameter's type says another's all the same, so the premise at `List(Bool)` is not taken where `_ys` is written a `List(Nat)`. One written a `List(Bool)` takes it, and one that is no list is refused where it stands.
#[test]
fn a_waiting_lambdas_annotation_is_read_ahead_of_a_premise() {
    let source = |lambda: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, print}
            concept Named(A: Type): pub Type { name: Nat }
            satisfy (@A: Type) -> Named(List(A)) { name = 1 }
            def told(@T: Type, @U: Type, use Named(List(U)), _read: (List(T), List(U)) -> Nat) -> Nat =>
                Named/name(@List(U));
            def under(use Named(List(Bool))) -> Nat =>
                told((${lambda}) => match xs | [] => 0 | [x, .._] => Nat/succ(x) end);
            def other: Named(List(Bool)) = Named { name = 2 };
            print(Nat/to_str(under(use other)))
            "#,
            lambda
        )
    };

    for (lambda, printed) in [
        ("xs, _ys: List(Nat)", "1"),
        ("xs: List(Nat), _ys: List(Nat)", "1"),
        ("xs, _ys: List(Bool)", "2"),
        ("xs, _ys", "2"),
    ] {
        assert_eq!(
            String::from_utf8_lossy(&run(&source(lambda))),
            printed,
            "{lambda}"
        );
    }

    let report = error(&source("xs, _ys: Nat"));
    assert!(
        report.contains("type mismatch") && report.contains("inferred: `Nat`"),
        "{report}"
    );

    // A premise a later type of the call names is answered after the call's other choices, and the annotation ahead of them all.
    let named_after = |lambda: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, print}
            concept Named(A: Type): pub Type { name: Nat }
            satisfy (@A: Type) -> Named(List(A)) { name = 1 }
            struct Slot(K: Type, use Named(K)): pub Type { n: Nat }
            def told(@T: Type, @U: Type, use Named(List(U)), _read: (T, List(U)) -> Nat, _a: T) -> Slot(List(U)) =>
                Slot { n = Named/name(@List(U)) };
            def under(use Named(List(Bool))) -> Nat => told((${lambda}) => 0, 3).n;
            def other: Named(List(Bool)) = Named { name = 2 };
            print(Nat/to_str(under(use other)))
            "#,
            lambda
        )
    };
    for (lambda, printed) in [
        ("_x, _ys: List(Nat)", b"1"),
        ("_x: Nat, _ys: List(Nat)", b"1"),
        ("_x, _ys", b"2"),
    ] {
        assert_eq!(run(&named_after(lambda)), printed, "{lambda}");
    }
}

/// So it is ahead of the type a number takes for want of any: `4` is an `Int` beside `_y: Int`, whichever of the two numbers is written first.
#[test]
fn a_waiting_lambdas_annotation_is_read_ahead_of_a_numbers_default() {
    for (parameters, arguments) in [("_b: U, _a: T", "4, 3"), ("_a: T, _b: U", "3, 4")] {
        let source = fill!(
            r#"
            use /std/{Nat, Int, Str, Show, print}
            def told(@T: Type, @U: Type, use Show(U), read: (T, U) -> U, ${parameters}) -> Str => Show/show(read(_a, _b));
            print(told((_x, y: Int) => y + -5, ${arguments}))
            "#,
            parameters,
            arguments
        );
        assert_eq!(run(&source), b"-1", "{parameters}");
    }
}

/// An annotation that leaves a part of itself open says that part of nothing, a `let`'s name whose value holds a hole among them, so it ends the asking and the call is read on.
#[test]
fn an_annotation_that_solves_nothing_ends_the_asking() {
    let source = r#"
        use /std/{Nat, Bool, List, print}
        struct Run(@A: Type): pub Type { items: List(A) }
        concept Named(A: Type): pub Type { name: Nat }
        satisfy (@A: Type) -> Named(List(A)) { name = 1 }
        def told(@T: Type, @U: Type, use Named(List(T)), _read: (List(T), U) -> Nat) -> Nat => Named/name(@List(T));
        def under(use Named(List(Bool)), one: Nat) -> Nat =>
            let S = Run();
            let n = told((_xs, _ys: S) => 0);
            let _r: S = Run { items = [one] };
            n;
        def other: Named(List(Bool)) = Named { name = 2 };
        print(Nat/to_str(under(use other, 3)))
        "#;
    assert_eq!(run(source), b"2");
}

// A lambda handed a premise is read once the arguments beside it have said what its concept is applied to, though it is written first: a type a call of its body reads, a numeral's type, and an implicit its body would otherwise settle by itself. What an annotation of its gives needs no waiting for, the parameter's type being the unknown or holding it beneath type formers alone, so a literal beside it is read at that; what an annotation only follows from, or leaves out, `Run()` as `Run(@_)`, is waited for still, and what is written beside a hole is given all the same.
#[test]
fn a_lambda_handed_a_premise_waits_for_what_its_concept_is_applied_to() {
    let picked = r#"
        use /std/{Nat, Bool, Str, print}
        use /std/ops/{Number}
        induct Flag: (Bool) -> Type | flag(b: Bool): (b) end
        def Pick(b: Bool, A: Type) -> Type => match b | true => A | false => Str end;
        concept Named(K: Type): Type { of: Type }
        satisfy Named(Nat) { of = (Nat) -> Nat }
        def bump: Named/of(@Nat) = (n) => n + 1;
        "#;
    let called = r#"
        def after(@b: Bool, body: (use Named(Pick(b, Nat))) -> Nat, at: Flag(b)) -> Nat => 0;
        print(Nat/to_str(after((use _) => let f: Named/of(@Nat) = bump; f(2), Flag/flag(false))))
        "#;
    let numeral = r#"
        def after(@b: Bool, A: Type, body: (use Number(Pick(b, A))) -> Nat, at: Flag(b)) -> Nat => 0;
        def two(A: Type, use Number(A), count: (A) -> Nat) -> Nat =>
            after(A, (use _) => count(2), Flag/flag(false));
        print(Nat/to_str(two(Nat, (n) => n)))
        "#;
    // `Str` follows from the flag and does not say it, so the premise is as open beside the annotation as without it.
    let followed = |parameter: &str| {
        fill!(
            r#"
            def after(@b: Bool, body: (use Named(Pick(b, Nat)), Pick(b, Nat)) -> Nat, at: Flag(b)) -> Nat => 0;
            print(Nat/to_str(
                after((use _, ${parameter}) => let f: Named/of(@Nat) = bump; f(2), Flag/flag(false))))
            "#,
            parameter
        )
    };
    let keyed = r#"
        use /std/{Nat, Int, Bool, List, print}
        concept Key(K: Type): Type { same(K, K) -> Bool }
        satisfy Key(Nat) { same(a, b) => a == b }
        satisfy Key(Int) { same(a, b) => a == b }
        def after(@T: Type, body: (use Key(T)) -> Bool, x: T) -> Nat => 0;
        def given(@T: Type, body: (use Key(T), T) -> Bool, x: T) -> Nat => 0;
        def among(@T: Type, body: (use Key(T), List(T)) -> Bool, x: T) -> Nat => 0;
        struct Run(@A: Type): Type { items: List(A) }
        struct Both(@A: Type, B: Type): Type { one: A, two: B }
        def through(@T: Type, body: (use Key(T), Run(@T)) -> Bool, x: T) -> Nat => 0;
        def paired(@S: Type, @T: Type, body: (use Key(T), Both(@S, T)) -> Bool, x: T, y: S) -> Nat => 0;
        def listed(@S: Type, @T: Type, body: (use Key(T), List(Both(@S, T))) -> Bool, x: T, y: S) -> Nat => 0;
        def two: Nat = 2;
        def i: Int = -2;
        "#;
    let last = |call: &str| format!("print(Nat/to_str({call}))\n");
    for source in [
        format!("{picked}{called}"),
        format!("{picked}{numeral}"),
        format!("{picked}{}", followed("x: Str")),
        format!("{picked}{}", followed("x")),
        format!(
            "{keyed}{}",
            last(r#"after((use _) => Key/same(two, two), "s")"#)
        ),
        format!("{keyed}{}", last("given((n: Int) => Key/same(n, n), 2)")),
        format!("{keyed}{}", last("given((n: Int) => Key/same(n, n), i)")),
        format!(
            "{keyed}{}",
            last(
                "among((ns: List(Int)) => match ns | [n, .._] => Key/same(n, n) | [] => true end, 2)"
            )
        ),
    ] {
        assert_eq!(run(&source), b"0", "{source}");
    }
    for call in [
        "through((ns: Run(@Int)) => match ns.items | [n, .._] => Key/same(n, n) | [] => true end, 2)",
        r#"through((ns: Run(@_)) => Key/same(two, two), "s")"#,
        r#"through((ns: Run()) => Key/same(two, two), "s")"#,
        "paired((ns: Both(@Nat, Int)) => Key/same(ns.two, ns.two), 2, two)",
        "paired((ns: Both(@_, Int)) => Key/same(ns.two, ns.two), 2, two)",
        "paired((ns: Both(Int)) => Key/same(ns.two, ns.two), 2, two)",
        "listed((ns: List(Both(@_, Int))) => match ns | [n, .._] => Key/same(n.two, n.two) | [] => true end, 2, two)",
    ] {
        let source = format!("{keyed}{}", last(call));
        assert_eq!(run(&source), b"0", "{source}");
    }
    let refused = error(&format!(
        "{keyed}{}",
        last(r#"through((ns: Run(@Nat)) => Key/same(two, two), "s")"#)
    ));
    assert!(refused.contains("type mismatch"), "{refused}");
}

// A witness whose annotation applies a type that is no concept is refused as naming none, at the annotation, rather than as a function applied; a concept that takes no parameter, applied, keeps the refusal its application meets, since its head is a concept.
#[test]
fn a_witness_applying_no_concept_is_refused_as_naming_none() {
    let refused = |declarations: &str| {
        error(&fill!(
            "use /std/{Nat, Bool}\n${declarations}\n/std/print(\"\")\n",
            declarations
        ))
    };

    let intrinsic = refused("satisfy Nat(Nat) { }");
    assert!(
        intrinsic.contains("not a concept")
            && intrinsic.contains("`Nat(Nat)` applies a head that is no concept"),
        "{intrinsic}"
    );
    let defined = refused("def Alias: Type = Nat;\nsatisfy Alias(Nat) { }");
    assert!(
        defined.contains("not a concept")
            && defined.contains("`Alias(Nat)` applies a head that is no concept"),
        "{defined}"
    );
    let parameterless =
        refused("concept Flag: Type { on: Bool, }\nsatisfy Flag(Nat) { on = true }");
    assert!(
        parameterless.contains("not a function")
            && !parameterless.contains("applies a head that is no concept"),
        "{parameterless}"
    );
}

/// A definition under a type former is weighed as it reduces, as one that stands alone is: under a `List` that comes to the head itself it is refused as the same premise written out is, and one that comes to less is taken.
#[test]
fn a_premise_holding_a_definition_under_a_list_is_weighed_as_it_reduces() {
    let over = |premise: &str, head: &str| {
        fill!(
            r#"
            use /std/{Nat, List, Option, print}
            concept Grows(A: Type): Type { size(A) -> Nat }
            def Held: Type = Option(Nat);
            def One(A: Type) -> Type => Option(A);
            satisfy (@A: Type, use Grows(List(${premise}))) -> Grows(List(${head})) { size = (_) => 1 }
            print("ok")
            "#,
            premise,
            head
        )
    };

    for premise in ["Option(Nat)", "Held"] {
        let message = error(&over(premise, "Option(A)"));
        assert!(
            message.contains("non-regular premise"),
            "{premise}: {message}"
        );
    }
    for premise in ["Option(A)", "One(A)"] {
        assert_eq!(run(&over(premise, "Option(Option(A))")), b"ok", "{premise}");
    }
}

/// A premise in scope is matched as a declared witness is, by a comparison that chooses nothing: at `Tagged(Gap(n - 1))` it does not say what `k` is in `Tagged(Gap(k - 1))`, and the call says so. It answers where the call says it, and where the type leaves `k` one answer.
#[test]
fn a_premise_in_scope_gives_a_call_no_operand_of_an_operation() {
    let source = |premise: &str, call: &str| {
        fill!(
            r#"
            use /std/{Nat}
            pub concept Tagged(T: Type): Type { tag: Nat }
            pub induct Gap: (Nat) -> Type | gap(n: Nat): (n) end
            pub def get(@k: Nat, use Tagged(Gap(${premise})), n: Nat) -> Nat =>
                Tagged/tag(@Gap(${premise})) + n;
            pub def outer(k: Nat, use Tagged(Gap(${premise}))) -> Nat => ${call};
            /std/print("ok")
            "#,
            premise,
            call,
        )
    };

    let report = error(&source("k - 1", "get(2)"));
    assert!(
        report.contains("no witness\n│  wanted: `Tagged(Gap(? - 1))`"),
        "{report}"
    );
    assert_eq!(run(&source("k - 1", "get(@k, 2)")), b"ok");
    assert_eq!(run(&source("k", "get(2)")), b"ok");
}

/// A premise over an applied family gives a call no family either: `F(Bool, A)` against `G(Bool, A)` holds at `F := G` and wherever else `F` comes to it, so where nothing but the premise names one the author writes it, and what the premise then has one answer for, it gives: `S` as `Point`, which the lambda reads.
#[test]
fn a_premise_in_scope_gives_a_call_no_family_its_arguments_leave_out() {
    let source = |premise: &str, answer: &str, call: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}
            use /std/ops/{Monad}
            struct Point: pub Type { x: Nat }
            def inner(@F: (Type, Type) -> Type, use Monad((A: Type) => F(Bool, A))) -> Nat => 1;
            def each(
                @F: (Type, Type) -> Type,
                @S: Type,
                use Monad((A: Type) => F(S, A)),
                _k: ({S, Nat}) -> Nat,
            ) -> F(S, Nat) => Monad/pure(1);
            def _by(@G: (Type, Type) -> Type, use Monad((A: Type) => ${premise})) -> ${answer} => ${call};
            /std/print("ok")
            "#,
            premise,
            answer,
            call,
        )
    };

    let report = error(&source("G(Bool, A)", "Nat", "inner()"));
    assert!(
        report.contains("the 1st argument of the witness wanted")
            && report.contains("was not inferred")
            && report.contains("`inner(@...)`"),
        "{report}"
    );
    assert_eq!(run(&source("G(Bool, A)", "Nat", "inner(@G)")), b"ok");

    let each = |call| source("G(Point, A)", "G(Point, Nat)", call);
    let report = error(&each("each((t) => t.0.x)"));
    assert!(
        report.contains("undetermined type")
            && report.contains("the implicit argument `S` of `each`"),
        "{report}"
    );
    assert_eq!(run(&each("each(@G, (t) => t.0.x)")), b"ok");
    assert_eq!(run(&each("each((t: {Point, Nat}) => t.0.x)")), b"ok");
}
