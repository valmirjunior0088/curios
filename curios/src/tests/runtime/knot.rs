//! A recursive value knot: what is forced before it is read, and what traps rather than reading a hole.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_pipeline::{Judging, test_support::enter_core_text_with_prelude},
};

/// `source` after `late`, which answers its argument through a loop longer than the compile-time evaluator follows, so a top-level value reading it is computed as the program runs.
fn over_late(source: &str) -> String {
    fill!(
        r#"
        use /std/{Bool, Nat, Bytes, Byte, List, Io, Parse, Proc, print}
        let spin(k: Nat, acc: Nat) -> Nat =>
            match k | 0 => acc | j + 1 => spin(j, (acc + j) % 7) end;
        let late(n: Nat) -> Nat => match spin(100000, 0) | 3 => n | _ => 0 end;
        ${source}
        "#,
        source
    )
}

/// A knot mixing a function member with value members whose initializers build closures *through a call* — `wrap(…)` here, the `bind`/`peek` combinators in `/std/Toml/values` — where one value's closure captures, via the function member, a value initialized later. Every knot ties through cells, so `second`'s closure — a non-member born inside an initializer, calling `helper`, which reads `first` — reads a cell rather than capturing a value that does not exist yet.
#[test]
fn a_closure_built_by_a_call_inside_a_knot_reaches_a_later_member() {
    assert_eq!(
        run(&over_late(
            r#"
        let wrap(k: Nat, f: (Nat) -> Nat) -> (Nat) -> Nat =>
            match k | 0 => f | _ => (n) => f(n) end;
        let first: (Nat) -> Nat =
            wrap(late(1), (n) => match n | 0 => 5 | p + 1 => second(p) end);
        let second: (Nat) -> Nat = wrap(late(1), (n) => helper(n));
        let helper(n: Nat) -> Nat => first(n);
        print(Nat/to_str(first(3)))
        "#
        )),
        b"5"
    );
}

/// A value is forced by need, so neither the order the two are written in nor the order of their names decides anything: `build(late(1))` reads the other through `build`, and reading it runs its initializer first, whichever of the two comes first by either order.
#[test]
fn an_initializer_calling_a_function_that_reads_another_value_forces_it_first() {
    for (table, size) in [("a", "z"), ("z", "a")] {
        let declared = [
            fill!("let ${table}: Nat = build(late(1));", table),
            fill!("let ${size}: Nat = late(1) + 41;", size),
        ];
        for [first, second] in [[&declared[0], &declared[1]], [&declared[1], &declared[0]]] {
            assert_eq!(
                run(&over_late(&fill!(
                    r#"
                    ${first}
                    let build(n: Nat) -> Nat => n + ${size};
                    ${second}
                    print(Nat/to_str(${table}))
                    "#,
                    first,
                    size,
                    second,
                    table
                ))),
                b"43"
            );
        }
    }
}

/// A value is computed where a path reads it and nowhere else: `h` reads `d` in one arm, so applied to `false` it answers `7` and `d`'s initializer, which refuses a capacity past the runtime's, never runs; applied to `true` it reads `d`, and the refusal stands.
#[test]
fn a_value_an_arm_not_taken_reads_is_not_computed() {
    let program = |count: &str| {
        over_late(&fill!(
            r#"
            let h(b: Bool) -> Nat => match b | true => d | false => 7 end;
            let d: Nat = Nat/shl(1, late(1) * 200000000000);
            let main() -> Io({}) =>
                print(Nat/to_str(h(List/length(Proc/args()!) == ${count})));
            main()
            "#,
            count
        ))
    };

    assert_eq!(run(&program("5")), b"7");
    let error = error(&program("0"));
    assert!(
        error.contains("past what the runtime can hold"),
        "the arm taken reads `d`, whose initializer refuses: {error}"
    );
}

/// The stepper is never called by the initializer: it is handed to `List/fold`, which applies it through a loop of its own, reaching it as a capture. Forced by need, the read of the other value inside the stepper runs that value's initializer, whichever of the two comes first by name.
#[test]
fn a_stepper_a_fold_applies_inside_an_initializer_forces_what_it_reads() {
    for (table, size) in [("a", "z"), ("z", "a")] {
        assert_eq!(
            run(&over_late(&fill!(
                r#"
                let ${table}: Nat = List/fold([late(1)], 0, (x, acc) => x + acc + ${size});
                let ${size}: Nat = late(1) + 40;
                print(Nat/to_str(${table}))
                "#,
                table,
                size
            ))),
            b"42"
        );
    }
}

/// The read no analysis sees: `p` is a parser over the value `size`, and `n`'s initializer runs it at once through `Parse/run`, which applies `p`'s step as a *projected closure*. Forced by need that read simply runs `size`'s initializer — `42`. What remains for the runtime is the cycle below.
#[test]
fn a_value_read_through_a_closure_the_verifier_cannot_see_is_forced() {
    assert_eq!(
        run(&over_late(
            r#"
        let p: Parse(Bytes, Nat) = Parse/map(Parse/bytes/byte(), (b) => Byte/to_nat(b) + size);
        let n: Nat =
            match Parse/run(p, 0x[0x01])
            | success(v) => v
            | failure(_) => 0
            end;
        let size: Nat = late(1) + 40;
        print(Nat/to_str(n))
        "#
        )),
        b"42"
    );
}

/// The cycle the verifier can see without any summary: `p`'s initializer hands `p` to `Parse/map`, which reads it, so forcing `p` forces `p`. A direct self-read is an edge of the cycle graph like any other, whether or not anything else reads the value.
#[test]
fn a_value_reading_itself_is_refused_before_it_can_trap() {
    let error = error(
        r#"
        use /std/{Nat, Bytes, Parse, print}
        let p: Parse(Bytes, Nat) = Parse/or(Parse/map(Parse/bytes/byte(), (_) => 1), Parse/map(p, (n) => n));
        match Parse/run(p, 0x[0x01])
        | success(v) => print(Nat/to_str(v))
        | failure(_) => print("0")
        end
        "#,
    );
    assert!(
        error.contains("evaluates itself") && !error.contains("panic:"),
        "the self-read must be refused at compile time: {error}"
    );
}

// What an initializer evaluates is read through the arm its constructed scrutinee takes alone: `n` matches `Tree/leaf()`, so its `node` arm, which calls the witness `n` belongs to, never runs as the witness is initialized, and the program prints `n`. The refusal matches a node, whose arm, now taken, evaluates the witness as it is initialized.
#[test]
fn an_initializer_is_read_through_the_arm_its_constructed_scrutinee_takes() {
    let program = |scrutinee: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}

            induct Tree: Type | leaf() | node(Tree, Tree) end

            concept Same(A: Type): Type { same(A, A) -> Bool, n: Nat }

            satisfy Same(Tree) {
                same(a, b) =>
                    match a
                    | leaf() => match b | leaf() => true | node(_, _) => false end
                    | node(l, r) => match b | leaf() => false | node(p, q) => Same/same(l, p) && Same/same(r, q) end
                    end,
                n = match ${scrutinee} | leaf() => 0 | node(l, m) => match Same/same(l, m) | true => 0 | false => 0 end end,
            }

            /std/print(Nat/to_str(Same/n(@Tree)))
            "#,
            scrutinee
        )
    };

    assert_eq!(run(&program("Tree/leaf()")), b"0");
    let refused = error(&program("Tree/node(Tree/leaf(), Tree/leaf())"));
    assert!(
        refused.contains("evaluates itself as it is initialized"),
        "{refused}"
    );
}

/// A read of the value being computed that only a transformation brings into view, in an arm no run takes, refuses nothing: evaluation answers the call of `id`, the recursion is specialized or inverted, and a description is handed to a function that drops it, each in an initializer whose value prints.
#[test]
fn a_read_a_transformation_brings_into_view_refuses_no_program_that_runs() {
    for source in [
        r#"
        let id(f: (Nat) -> Nat) -> (Nat) -> Nat => f;
        let n: Nat = id((b) => match b | 0 => n | k + 1 => k + 5 end)(late(1));
        print(Nat/to_str(n))
        "#,
        r#"
        let deep(d: Nat, h: (Nat) -> Nat) -> (Nat) -> Nat =>
            match d
            | 0 => h
            | k + 1 =>
                let g: (Nat) -> Nat = deep(k, h);
                match g(1) | 0 => h | j + 1 => g end
            end;
        let n: Nat = deep(late(0), (b) => match b | 0 => n | k + 1 => k + 5 end)(1);
        print(Nat/to_str(n))
        "#,
        r#"
        induct Way: Type | direct() | other(Way) end
        let go(way: Way, h: (Nat) -> Nat, x: Nat) -> Nat =>
            let f: (Nat) -> Nat =
                match way
                | direct() => h
                | other(rest) => let v = go(rest, h, x); (y) => v + y
                end;
            f(x);
        let n: Nat = go(Way/direct(), (b) => match b | 0 => 5 | k + 1 => n + k end, late(0));
        print(Nat/to_str(n))
        "#,
        r#"
        let keep(g: () -> Nat) -> Nat => 1;
        let f: (Io({})) -> Nat = match late(0) | 0 => (_) => 4 | _ => (_) => 5 end;
        let n: Nat = f(print("never")) + keep(() => n);
        print(Nat/to_str(n))
        "#,
    ] {
        assert_eq!(run(&over_late(source)), b"5", "{source}");
    }
}

/// A description an initializer hands to a function it was given is not performed: `n` is computed, and nothing is printed but it.
#[test]
fn an_initializer_hands_a_description_on_without_performing_it() {
    let source = over_late(
        r#"
        induct Tag: (Io({})) -> Type | tag(d: Io({})): (d) end
        let after(x: Nat, d: Io({})) -> Io({}) => d;
        let keep(g: () -> Nat) -> Nat => 1;
        let ask(@d: Io({}), f: (Io({})) -> Nat, _: (Nat) -> Tag(d)) -> Nat => f(d);
        let f: (Io({})) -> Nat = match late(0) | 0 => (_) => 4 | _ => (_) => 5 end;
        let n: Nat = ask(f, (x) => Tag/tag(after(x, print("never")))) + keep(() => n);
        print(Nat/to_str(n))
        "#,
    );

    assert_eq!(run(&source), b"5");
}

/// An initializer that performs an effect does so in an arm no run takes, and is admitted: `d` is a function only where `f(x)` is `true`, and it is read under `f(x)` being `false`. No spelling of Curios reaches the operation's own node here, so the text is Curios/Core.
#[test]
fn an_initializer_may_perform_in_an_arm_no_run_takes() {
    let text = r"
        let /Kind: (b: #BoolType) -> Type =
            (b: #BoolType) =>
                #{goal = Type}
                match b | false => #IoType({}) | true => () -> #NatType end;

        let /keep: (_g: () -> #NatType) -> #NatType =
            (_g: () -> #NatType) => 1;

        let /pick: (f: (#NatType) -> #BoolType, x: #NatType, b: #BoxType(#NatType)) -> #NatType =
            (f: (#NatType) -> #BoolType, x: #NatType, b: #BoxType(#NatType)) =>
                #{goal = #NatType}
                match f(x)
                | false =>
                    let d: /Kind(f(x)) = #BoxSet(#NatType, b, 1);
                    #{goal = #NatType}
                    match f(x)
                    | false => 5
                    | true =>
                        #{node = Rec, descends = true}
                        (let n: #NatType =
                            #NatAdd(d(), /keep(() => n));
                        n)
                    end
                | true => 0
                end;
        ";

    if let Err(error) = enter_core_text_with_prelude(&Judging::default(), text) {
        panic!("{error:?}");
    }
}

/// The same reads where a run takes them stop the program at the value, by its name, whether the read is answered as it is or placed in a list or a tuple: the compiler could not follow the call that reads it, and evaluation, which can, refuses nothing in its place.
#[test]
fn a_read_a_transformation_brings_into_view_stops_the_run_that_takes_it() {
    for (name, source) in [
        (
            "/n",
            r#"
        use /std/{Nat}
        let id(f: (Nat) -> Nat) -> (Nat) -> Nat => f;
        let n: Nat = id((b) => b + n)(1);
        /std/print(Nat/to_str(n))
        "#,
        ),
        (
            "/n",
            r#"
        use /std/{Nat}
        let id(f: () -> Nat) -> () -> Nat => f;
        let n: Nat = id(() => n)();
        /std/print(Nat/to_str(n))
        "#,
        ),
        (
            "/xs",
            r#"
        use /std/{Nat, List}
        let id(f: () -> List(Nat)) -> () -> List(Nat) => f;
        let xs: List(Nat) = id(() => [1, ..xs])();
        /std/print(Nat/to_str(List/length(xs)))
        "#,
        ),
        (
            "/p",
            r#"
        use /std/{Nat}
        let id(f: () -> {Nat, Nat}) -> () -> {Nat, Nat} => f;
        let p: {Nat, Nat} = id(() => (1, p.0))();
        /std/print(Nat/to_str(p.0))
        "#,
        ),
        (
            "/n",
            r#"
        use /std/{Nat, Byte, Parse}
        let n: Nat =
            match Parse/run(Parse/map(Parse/bytes/byte(), (b) => Byte/to_nat(b) + n), 0x[0x01])
            | success(v) => v
            | failure(_) => 0
            end;
        /std/print(Nat/to_str(n))
        "#,
        ),
    ] {
        let error = error(source);
        assert!(
            error.contains(&format!(
                "panic: the recursive value `{name}` was read while its own initializer was still running"
            )),
            "{source}\n{error}"
        );
    }
}
