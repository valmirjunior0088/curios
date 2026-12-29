//! Erasure removes proofs; optimization removes unused total values, but preserves calls that may diverge — and a program pays for nothing it does not name.

use {crate::test_support::*, curios_common::fill};

// A `Prop` family is proof-irrelevant, so erasure drops its inhabitants wholesale. Classifying `Eq`'s `refl(@z : A)` payload on its own abstract `A` would keep it, and rebuilding the constructor would compute the field from binders the same erasure had dropped — `Eq/cong` erasing to `apply f(unit)`. A proof bound as a top-level item is not computed at all (see `a_top_level_proof_does_not_run_before_the_program`), so what this holds is the classification.
#[test]
fn proof_bound_as_a_statement_does_not_run_its_certificate() {
    let source = r#"
        use /std/{Nat, Eq, prove}
        def a : Nat = 6;
        def b : Nat = 7;
        def p : Eq()(a + (b - a), b) = Nat/sub/add_back(a, b, prove());
        /std/print("ok")
        "#;
    assert_eq!(run(source), b"ok");
}

// A proof bound by a local `let` is a kept slot holding nothing: the name is bound and the proof is not computed. Its certificate contributes no runtime recursion.
#[test]
fn a_let_bound_proof_leaves_no_computation_behind() {
    let source = r#"
        use /std/{Nat, List, Io, Proc, Byte, prove}
        use /std/Nat/{le}
        use /std/Bool/{Holds}
        def use_it(a: Nat, b: Nat, _p: Holds(a <= b)) -> Nat => a + b;
        Io/bind(Proc/args(), (args) =>
            let n = List/length(args);
            let p = le/trans(@n, @n, @n + 1, le/refl(n), prove());
            Proc/exit(Byte/low(use_it(n, n + 1, p))))
        "#;
    let optimized = cps_optm(source);
    assert!(
        !optimized.contains("trans"),
        "the proof's recursion reached the optimized program:\n{optimized}"
    );
}

// A proof bound as a top-level item contributes no initialization work. Its certificate is erased before the program begins, wherever the proof is bound.
#[test]
fn a_top_level_proof_does_not_run_before_the_program() {
    let source = r#"
        use /std/{Nat, print}
        use /std/Bool/{True}
        use /std/Nat/{le}
        use /std/Bool/{Holds}
        def p: Holds(300 <= 301) = le/trans(@300, @300, @301, le/refl(300), True/qed());
        print("ok")
        "#;
    let optimized = cps_optm(source);
    assert!(
        !optimized.contains("trans"),
        "the proof's recursion reached the optimized program:\n{optimized}"
    );
    assert_eq!(run(source), b"ok");
}

// A proof and a type written in a list are held as stand-ins, as one bound or passed is: a computation their arguments name, which need not return, is not in the program. The same computation beside a number is.
#[test]
fn a_proof_or_a_type_in_a_list_is_not_computed() {
    let optimized = |element: &str, value: &str| {
        cps_optm(&fill!(
            r#"
            use /std/{Nat, List, Proc}
            use /std/Bool/{True}
            def spin(n: Nat) -> Nat => spin(n);
            def first(a: Nat, _: Nat) -> Nat => a;
            def closed(_: Nat) -> True => True/qed();
            def Wide(_: Nat) -> Type => Nat;
            def entry() -> /std/Io({}) =>
                let n = List/length(Proc/args()!);
                let held: List(${element}) = [${value}];
                /std/print(Nat/to_str(List/length(held)));
            entry()
            "#,
            element,
            value,
        ))
    };

    for (element, value) in [
        ("True", "closed(first(0, spin(n)))"),
        ("Type", "Wide(spin(n))"),
    ] {
        let program = optimized(element, value);
        assert!(!program.contains("/spin"), "{value}:\n{program}");
    }
    assert!(
        optimized("Nat", "first(0, spin(n))").contains("/spin"),
        "what a number's arguments compute is in the program"
    );
}

// A type an arm answers is its stand-in too, where another arm answers a number the program computes.
#[test]
fn a_type_an_arm_answers_is_not_computed() {
    let optimized = |kind: &str, number: &str| {
        cps_optm(&fill!(
            r#"
            use /std/{Nat, Bool, List, Proc}
            def spin(n: Nat) -> Nat => spin(n);
            def Wide(_: Nat) -> Type => Nat;
            def K(b: Bool) -> Type => match b | true => Type | false => Nat end;
            def at(b: Bool, n: Nat) -> K(b) => match b | true => ${kind} | false => ${number} end;
            def take(b: Bool, _: K(b)) -> Nat => 4;
            def entry() -> /std/Io({}) =>
                let n = List/length(Proc/args()!);
                /std/print(Nat/to_str(take(n < 100, at(n < 100, n))));
            entry()
            "#,
            kind,
            number,
        ))
    };

    let program = optimized("Wide(spin(n))", "3");
    assert!(!program.contains("/spin"), "{program}");
    assert!(
        optimized("Wide(n)", "spin(n)").contains("/spin"),
        "what the number's arm computes is in the program"
    );
}

// A match on an equation that moves its goal is a function of the side moved, applied where it stands, and the value it hands on is all the program keeps of it: neither side is computed for it, nor the proof that they are one. Asked for by the program itself, the right side stays in it.
#[test]
fn a_value_carried_along_an_equation_leaves_no_side_behind() {
    let source = |shown: &str| {
        fill!(
            r#"
        use /std/{Nat, Eq, Fmt, List, Proc}
        induct Vec(A: Type): (n: Nat) -> Type
        | nil(): (0)
        | cons(n: Nat, x: A, xs: Vec(A)(n)): (n + 1)
        end
        def total(@n: Nat, v: Vec(Nat)(n)) -> Nat => match v | nil() => 0 | cons(_, x, xs) => x + total(xs) end;
        def ones(n: Nat) -> Vec(Nat)(n) => match n | 0 => Vec/nil() | m + 1 => Vec/cons(m, 1, ones(m)) end;
        def left(n: Nat) -> Nat => match n | 0 => 0 | m + 1 => left(m) + left(m) + 1 end;
        def right(n: Nat) -> Nat => match n | 0 => 0 | m + 1 => right(m) + right(m) + 1 end;
        def alike(n: Nat) -> Eq()(left(n), right(n)) =>
            match n | 0 => Eq/refl() | m + 1 => Eq/cong((k: Nat) => k + k + 1, alike(m)) end;
        def carried(n: Nat, v: Vec(Nat)(left(n))) -> Vec(Nat)(right(n)) =>
            match alike(n) | refl() => v end;
        let n = List/length(Proc/args()!) + 3;
        Fmt/print("%\n")(${shown})
        "#,
            shown
        )
    };
    let carried = source("total(carried(n, ones(left(n))))");
    let optimized = cps_optm(&carried);
    assert!(
        !optimized.contains("/right") && !optimized.contains("/alike"),
        "what the equation is between reached the optimized program:\n{optimized}"
    );
    assert!(
        cps_optm(&source("total(carried(n, ones(left(n)))) + right(n)")).contains("/right"),
        "a side the program asks for is in it"
    );
    assert_eq!(run(&carried), b"7\n");
}

// A side of an equation is computed only where something may read it: one that need not end is not in the program for a value carried from it, nor for one carried to it, whose match is a function applied to that side, as it is not for one read at a type that names it. Asked for by the program itself, it is.
#[test]
fn a_value_carried_along_an_equation_computes_neither_side() {
    let optimized = |shown: &str| {
        cps_optm(&fill!(
            r#"
        use /std/{Nat, Eq, Fmt, List}
        induct Vec(A: Type): (n: Nat) -> Type
        | nil(): (0)
        | cons(n: Nat, x: A, xs: Vec(A)(n)): (n + 1)
        end
        def spin(n: Nat) -> Nat => spin(n + 1);
        def head(@n: Nat, v: Vec(Nat)(n)) -> Nat => match v | nil() => 0 | cons(_, x, _) => x end;
        def seven: Vec(Nat)(1) = Vec/cons(0, 7, Vec/nil());
        def there(f: (Nat) -> Nat, l: List(Nat), v: Vec(Nat)(List/length(List/map(l, f)))) -> Vec(Nat)(List/length(l)) =>
            match List/map/length(l, f) | refl() => v end;
        def back(f: (Nat) -> Nat, l: List(Nat), v: Vec(Nat)(List/length(l))) -> Vec(Nat)(List/length(List/map(l, f))) =>
            match Eq/sym(List/map/length(l, f)) | refl() => v end;
        def direct(f: (Nat) -> Nat, l: List(Nat), v: Vec(Nat)(List/length(List/map(l, f)))) -> Nat =>
            match v | nil() => 0 | cons(_, x, _) => x end;
        Fmt/print("%\n")(${shown})
        "#,
            shown
        ))
    };

    for shown in [
        "head(@1, there(spin, [5], seven))",
        "head(@1, back(spin, [5], seven))",
        "direct(spin, [5], seven)",
    ] {
        let program = optimized(shown);
        assert!(!program.contains("/spin"), "{shown}:\n{program}");
    }
    assert!(
        optimized("head(@1, there(spin, [5], seven)) + spin(0)").contains("/spin"),
        "a computation the program asks for is in it"
    );
}

// A match whose arms are told what its value's type says of an index is a function of that index, applied where it stands, and no run computes the index for it: one that need not end is not in the program, whether the value is matched already, is what a definition gives, or is a call an arm closes. It is where the program asks for it.
#[test]
fn an_index_a_value_is_matched_at_is_computed_by_nothing() {
    let source = |shown: &str| {
        fill!(
            r#"
        use /std/{Nat, Eq, Fmt, List, Proc}
        def spin(n: Nat) -> Nat => spin(n + 1);
        induct Two: pub Type | pair(a: Nat, c: Nat) end
        induct On: (Two) -> pub Type | on(b: Nat, c: Nat): (Two/pair(spin(b), c)) end
        induct At: (Nat, Two) -> pub Type
        | zero(c: Nat): (0, Two/pair(spin(0), c))
        | more(k: Nat, c: Nat): (k + 1, Two/pair(spin(k + 1), c))
        end
        def again(h: (Nat) -> Nat, x: On(Two/pair(spin(3), h(1)))) -> Nat =>
            match x | on(_, _) => match x | on(b, c) => b + c end end;
        def held: On(Two/pair(spin(3), 1 + 0)) = On/on(3, 1 + 0);
        def given(h: (Nat) -> Nat, g: (Nat) -> On(Two/pair(spin(3), h(1)))) -> Nat =>
            match g(3) | on(b, c) => b + c end;
        def at(m: Nat) -> At(m, Two/pair(spin(m), m + m)) =>
            match m | 0 => At/zero(0) | k + 1 => At/more(k, k + 1 + (k + 1)) end;
        def closed(m: Nat) -> Nat => match at(m) | zero(c) => c | more(k, c) => c + k end;
        let n = List/length(Proc/args()!) + 1;
        Fmt/print("%\n")(${shown})
        "#,
            shown
        )
    };

    for (shown, printed) in [
        ("again((m) => m * n, On/on(3, 1 * n))", "4"),
        ("match held | on(b, c) => b + c + n end", "5"),
        ("given((m) => m * n, (_) => On/on(3, 1 * n))", "4"),
        ("closed(n + 3)", "11"),
    ] {
        let program = source(shown);
        let optimized = cps_optm(&program);
        assert!(!optimized.contains("/spin"), "{shown}:\n{optimized}");
        assert_eq!(
            run(&program),
            format!("{printed}\n").into_bytes(),
            "{shown}"
        );
    }
    assert!(
        cps_optm(&source("closed(n + 3) + spin(n)")).contains("/spin"),
        "a computation the program asks for is in it"
    );
}

// A function applied to a side of an equation, its body a match on the equation, is applied to what its arm reads: the side by its parameter, or by the payload its constructor stands at, whichever equation tells the side.
#[test]
fn an_arm_that_reads_a_side_of_its_equation_is_handed_it() {
    let source = r#"
        use /std/{Nat, Eq, Fmt, List, Proc}
        def named(n: Nat, m: Nat, e: Eq()(n, m)) -> Nat =>
            ((x: Nat, e: Eq()(n, x)) => match e | refl() => x end)(m, e);
        def pinned(n: Nat, m: Nat, e: Eq()(n, m)) -> Nat =>
            ((x: Nat, e: Eq()(n, x)) => match e | refl(@z) => z end)(m, e);
        def through(n: Nat, m: Nat, e: Eq()(n, m), p: Eq()(m, n)) -> Nat =>
            ((x: Nat, e: Eq()(n, x), p: Eq()(x, n)) =>
                match e | refl() => match p | refl(@z) => z end end)(m, e, p);
        def told(n: Nat, m: Nat, k: Nat, e: Eq()(n, m), p: Eq()(m, k)) -> Nat =>
            ((x: Nat, y: Nat, e: Eq()(n, x), p: Eq()(x, y)) => match p | refl(@z) => z end)(m, k, e, p);
        let n = List/length(Proc/args()!) + 3;
        Fmt/print("% % % %\n")(named(n, n, Eq/refl()))(pinned(n, n, Eq/refl()))(through(n, n, Eq/refl(), Eq/refl()))(told(n, n, n, Eq/refl(), Eq/refl()))
        "#;

    assert_eq!(run(source), b"3 3 3 3\n");
}

// An arm that solves a variable to a term that computes reads the variable, which a run has the value of, for a hidden argument its goal gives.
#[test]
fn an_arm_computes_no_solution_its_goal_reads() {
    let source = r#"
        use /std/{Nat, Eq, Fmt, List, Proc}
        induct Held: (Nat) -> pub Type | held(@n: Nat): (n) end
        def slow(n: Nat, a: Nat) -> Nat => match n | 0 => a | k + 1 => slow(k, a + 1) end;
        def again(k: Nat, n: Nat, e: Eq()(n, slow(k, 0))) -> Held(n) =>
            match e | refl() => Held/held() end;
        def read(@n: Nat, h: Held(n)) -> Nat => match h | held(@m) => m end;
        let k = List/length(Proc/args()!) + 3;
        let n = slow(k, 0);
        Fmt/print("%\n")(read(again(k, n, Eq/refl())))
        "#;
    let text = anf(source).to_string();
    let arm = text
        .split("\nlet ")
        .find(|declared| declared.contains("$/again(~") && declared.contains("$/Held/held("))
        .expect("the function is in the program");

    assert!(!arm.contains("/slow("), "{arm}");
    assert_eq!(run(source), b"3\n");
}

// The termination verdict reaches the backend through `Function::droppable`: a total call with no observable effects and an unread result may be omitted even when its result is a value rather than a proof.
#[test]
fn an_unused_total_value_leaves_no_computation_behind() {
    let source = r#"
        use /std/{Nat, List, Io, Proc, Byte}
        def count(a: Nat, b: Nat) -> Nat =>
            match a | 0 => b | ap + 1 => count(ap, b + 1) end;
        Io/bind(Proc/args(), (args) =>
            let n = List/length(args);
            let _unused = count(n, n);
            Proc/exit(Byte/low(n)))
        "#;
    let optimized = cps_optm(source);
    assert!(
        !optimized.contains("count"),
        "the unused total value's recursion reached the optimized program:\n{optimized}"
    );
}

// An unread result alone does not license omission: retaining a call that may diverge preserves whether the program reaches its exit.
#[test]
fn an_unused_partial_value_is_still_computed() {
    let source = r#"
        use /std/{Nat, List, Io, Proc, Byte}
        def count(a: Nat, b: Nat) -> Nat =>
            match a | 0 => b | _ + 1 => count(a, b + 1) end;
        Io/bind(Proc/args(), (args) =>
            let n = List/length(args);
            let _unused = count(n, n);
            Proc/exit(Byte/low(n)))
        "#;
    let optimized = cps_optm(source);
    assert!(
        optimized.contains("count"),
        "the partial value's recursion was dropped from the optimized program:\n{optimized}"
    );
}

// The same law in an erased position stays non-strict: it is never evaluated, and the consumer still typechecks against it.
#[test]
fn proof_in_an_erased_position_is_not_evaluated() {
    let source = r#"
        use /std/{Nat, Eq, prove}
        def a : Nat = 6;
        def b : Nat = 7;
        def consume(x : Nat, y : Nat, p : Eq()(x + (y - x), y)) -> Nat => 42;
        /std/print(Nat/to_str(consume(a, b, Nat/sub/add_back(a, b, prove()))))
        "#;
    assert_eq!(run(source), b"42");
}

/// A program pays only for what it names: the standard library's parser web reaches a trivial entry not at all.
///
/// Parser factories and the descriptions the library still constructs are unreachable here. Pruning keeps their recursive grammars and the `Json`/`Parse`/`Flt/try_of_str` web out of an unrelated entry.
///
/// Asserted on the *optimized* CPS, which is the last place anything could still drop it, and by name rather than by size, so the reason a regression fails here is legible.
#[test]
fn a_trivial_program_retains_none_of_the_parser_web() {
    let cps = cps_optm(r#"/std/print("hi\n")"#);

    for absent in [
        "/std/Json/",
        "/std/Parse/",
        "/std/Toml/",
        "/std/Fmt/",
        "/std/Flt/grammar/",
    ] {
        assert!(
            !cps.contains(absent),
            "{absent} reaches an entry that names nothing of it:\n{}",
            &cps[..cps.len().min(4000)]
        );
    }
}

/// An application through a witness method is pure when the method it selects is pure, even though its callee is no bare function atom. Keep this initializer case independent of how the library spells its parser factories.
#[test]
fn an_unused_parser_built_through_a_witness_method_is_pruned() {
    let cps = cps_optm(
        r#"
        use /std/{Parse, Bytes, Nat}
        use /std/ops/{Monad}
        def unused: Parse(Bytes, Nat) =
            Monad/bind(Parse/pure(@Bytes, use _, @Nat, 7), (n: Nat) => Parse/pure(n + 1));
        /std/print("hi")
        "#,
    );
    assert!(!cps.contains("/unused"), "{cps}");
    assert!(!cps.contains("/std/Parse/"), "{cps}");
}

// A recursion on a bound runs as its step and nothing else: the proofs that keep the measure under the bound are erased, and the loop hands its step on unchanged, so the optimizer writes the step into the loop in the parameter's place. A loop still handed `step` would call it through a closure at every level.
#[test]
fn a_recursion_on_a_bound_is_fused_with_its_step() {
    let source = r#"
        use /std/{Nat, List, Io, Proc, Byte, prove}
        def sum_to(n: Nat) -> Nat =>
            Nat/descend(
                (k: Nat) => k,
                (_) => Nat,
                (k, ih) => match k | 0 => 0 | kp + 1 => k + ih(kp, prove()) end,
                n);
        Io/bind(Proc/args(), (args) => Proc/exit(Byte/low(sum_to(List/length(args)))))
        "#;
    let optimized = cps_optm(source);
    let loops = optimized
        .lines()
        .filter(|line| line.contains("Nat/descend/descend_within(") && line.ends_with(" ="))
        .collect::<Vec<_>>();
    assert!(!loops.is_empty(), "no loop to read:\n{optimized}");
    assert!(
        loops.iter().all(|parameters| !parameters.contains("$step")),
        "a loop is handed the step it should hold:\n{optimized}"
    );
}
