//! A recursive value knot: what is forced before it is read, and what traps rather than reading a hole.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_pipeline::{Judging, test_support::enter_core_text_with_prelude},
};

/// A knot mixing a function member with value members whose initializers build closures *through a call* — `wrap(…)` here, the `bind`/`peek` combinators in `/std/Toml/values` — where one value's closure captures, via the function member, a value initialized later. Every knot ties through cells, so `second`'s closure — a non-member born inside an initializer, calling `helper`, which reads `first` — reads a cell rather than capturing a value that does not exist yet. A number the host answers keeps both closures live as values, so neither is folded away before the knot is lowered.
#[test]
fn a_closure_built_by_a_call_inside_a_knot_reaches_a_later_member() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Str, List, Io, Proc, print}
        let wrap(f: (Nat) -> Nat) -> (Nat) -> Nat => (n) => f(n);
        let main() -> Io({}) =>
            let count = List/length(Proc/args()!);
            let first: (Nat) -> Nat =
                wrap((n) => match n | 0 => 0 | p + 1 => second(p) end)
            and second: (Nat) -> Nat =
                wrap((n) => helper(n))
            and helper(n: Nat) -> Nat => first(n);
            let f = match count % 2 | 0 => first | _ => second end;
            print(Nat/to_str(f(3)));
        main()
        "#),
        b"0"
    );
}

/// A knot's computed members are forced by need, so the order they are written in decides nothing: `table = build(len)` reads `size` through `build`, and reading it runs `size`'s initializer first — `43` whether `size` is written before or after.
#[test]
fn an_initializer_calling_a_function_that_reads_a_later_member_forces_it_first() {
    for (first, second) in [
        ("table: Nat = build(one)", "size: Nat = base + 1"),
        ("size: Nat = base + 1", "table: Nat = build(one)"),
    ] {
        assert_eq!(
            run(&fill!(
                r#"
                use /std/{Nat, Str, List, Io, Proc, print}
                let main() -> Io({}) =>
                    let one = List/length(Proc/args()!) + 1;
                    let base: Nat = one + 40
                    and ${first}
                    and build(n: Nat) -> Nat => n + size
                    and ${second};
                    print(Nat/to_str(table));
                main()
                "#,
                first,
                second
            )),
            b"43"
        );
    }
}

/// A member is computed where a path reads it and nowhere else: `h` reads `d` in one arm, so applied to `false` it answers `7` and `d`'s initializer, which refuses a capacity past the runtime's, never runs; applied to `true` it reads `d`, and the refusal stands.
#[test]
fn a_member_an_arm_not_taken_reads_is_not_computed() {
    let program = |flag: &str| {
        fill!(
            r#"
            use /std/{Bool, Nat, List, Io, Proc, print}
            let main() -> Io({}) =>
                let one = List/length(Proc/args()!) + 1;
                let h: (Bool) -> Nat = (b) => match b | true => d | false => 7 end
                and d: Nat = Nat/shl(1, one * 200000000000);
                print(Nat/to_str(h(one == ${flag})));
            main()
            "#,
            flag
        )
    };

    assert_eq!(run(&program("5")), b"7");
    let error = error(&program("1"));
    assert!(
        error.contains("past what the runtime can hold"),
        "the arm taken reads `d`, whose initializer refuses: {error}"
    );
}

/// The stepper is never called by the initializer: it is handed to `List/fold`, which applies it through the `go` it nests, reaching it as a capture. Forced by need, the read of `size` inside the stepper runs `size`'s initializer, in either order.
#[test]
fn a_stepper_a_fold_applies_inside_an_initializer_forces_what_it_reads() {
    for (first, second) in [
        (
            "table: Nat = List/fold([one], 0, (x, acc) => x + acc + size)",
            "size: Nat = one + 40",
        ),
        (
            "size: Nat = one + 40",
            "table: Nat = List/fold([one], 0, (x, acc) => x + acc + size)",
        ),
    ] {
        assert_eq!(
            run(&fill!(
                r#"
                use /std/{Nat, Str, List, Io, Proc, print}
                let main() -> Io({}) =>
                    let one = List/length(Proc/args()!) + 1;
                    let ${first}
                    and ${second};
                    print(Nat/to_str(table));
                main()
                "#,
                first,
                second
            )),
            b"42"
        );
    }
}

/// The read no analysis sees: `p` is a parser over the later member `size`, and `n`'s initializer runs it at once through `Parse/run`, which applies `p`'s step as a *projected closure*. Forced by need that read simply runs `size`'s initializer — `42`. What remains for the runtime is the cycle below.
#[test]
fn a_member_read_through_a_closure_the_verifier_cannot_see_is_forced() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Str, Bytes, Byte, List, Io, Result, Parse, Proc, print}
        let main() -> Io({}) =>
            let one = List/length(Proc/args()!) + 1;
            let p: Parse(Bytes, Nat) = Parse/map(Parse/bytes/byte(), (b) => Byte/to_nat(b) + size)
            and n: Nat =
                match Parse/run(p, 0x[0x01])
                | success(v) => v
                | failure(_) => 0
                end
            and size: Nat = one + 40;
            print(Nat/to_str(n));
        main()
        "#),
        b"42"
    );
}

/// An evaluation cycle hidden where the verifier cannot see it — `n`'s initializer runs `p`, whose step reads `n` — is met by forcing: `n` is read while its own initializer runs, and the empty result cell and consumed initializer channel are the cycle state.
#[test]
fn a_cycle_hidden_behind_a_closure_traps_at_the_member_being_forced() {
    let error = error(
        r#"
        use /std/{Nat, Str, Bytes, Byte, List, Io, Result, Parse, Proc, print}
        let main() -> Io({}) =>
            let bs = Bytes/of_nat(List/length(Proc/args()!) + 1);
            let p: Parse(Bytes, Nat) = Parse/map(Parse/bytes/byte(), (b) => Byte/to_nat(b) + n)
            and n: Nat =
                match Parse/run(p, bs)
                | success(v) => v
                | failure(_) => 0
                end;
            print(Nat/to_str(n));
        main()
        "#,
    );
    // The lowering emits `Panic(Cycle)` holding the member, and inlining the force function must preserve the refusal and the name it states.
    assert!(
        error.contains(
            "panic: the recursive value `n` was read while its own initializer was still running"
        ),
        "the stop must name the cycle and the member being forced: {error}"
    );
}

#[test]
fn a_member_reading_itself_is_refused_before_it_can_trap() {
    // The cycle the verifier can see without any summary: `p`'s initializer hands `p` to `Parse/map`, which reads it, so forcing `p` forces `p`. A direct self-read is an edge of the cycle graph like any other, whether or not anything else reads the member.
    let error = error(
        r#"
        use /std/{Nat, Str, Bytes, List, Io, Result, Parse, Proc, print}
        let main() -> Io({}) =>
            let bs = Bytes/of_nat(List/length(Proc/args()!) + 1);
            let p: Parse(Bytes, Nat) = Parse/or(Parse/map(Parse/bytes/byte(), (_) => 1), Parse/map(p, (n) => n));
            match Parse/run(p, bs)
            | success(v) => print(Nat/to_str(v))
            | failure(_) => print("0")
            end;
        main()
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
        use /std/{Nat}
        let id(f: (Nat) -> Nat) -> (Nat) -> Nat => f;
        let spin(k: Nat, acc: Nat) -> Nat =>
            match k | 0 => acc | j + 1 => spin(j, (acc + j) % 7) end;
        let n: Nat = id((b) => match b | 0 => n | k + 1 => k + 3 end)(spin(100000, 0));
        /std/print(Nat/to_str(n))
        "#,
        r#"
        use /std/{Nat, List, Io, Proc, print}
        let deep(d: Nat, h: (Nat) -> Nat) -> (Nat) -> Nat =>
            match d
            | 0 => h
            | k + 1 =>
                let g: (Nat) -> Nat = deep(k, h);
                match g(1) | 0 => h | j + 1 => g end
            end;
        let pick(x: Nat) -> Nat =>
            let n: Nat = deep(x, (b) => match b | 0 => n | k + 1 => k + 5 end)(1);
            n;
        let main() -> Io({}) => print(Nat/to_str(pick(List/length(Proc/args()!))));
        main()
        "#,
        r#"
        use /std/{Nat, List, Io, Proc, print}
        induct Way: Type | direct() | other(Way) end
        let go(way: Way, h: (Nat) -> Nat, x: Nat) -> Nat =>
            let f: (Nat) -> Nat =
                match way
                | direct() => h
                | other(rest) => let v = go(rest, h, x); (y) => v + y
                end;
            f(x);
        let pick(x: Nat) -> Nat =>
            let n: Nat = go(Way/direct(), (b) => match b | 0 => 5 | k + 1 => n + k end, x);
            n;
        let main() -> Io({}) => print(Nat/to_str(pick(List/length(Proc/args()!))));
        main()
        "#,
        r#"
        use /std/{Nat, List, Io, Proc, print}
        let keep(g: () -> Nat) -> Nat => 1;
        let pick(f: (Io({})) -> Nat) -> Nat =>
            let n: Nat = f(print("never")) + keep(() => n);
            n;
        let main() -> Io({}) =>
            let f: (Io({})) -> Nat = match List/length(Proc/args()!) | 0 => (_) => 4 | _ => (_) => 5 end;
            print(Nat/to_str(pick(f)));
        main()
        "#,
    ] {
        assert_eq!(run(source), b"5", "{source}");
    }
}

/// A description an initializer hands to a function it was given is not performed: `n` is computed, and the box it could have written holds what it held.
#[test]
fn an_initializer_hands_a_description_on_without_performing_it() {
    let source = r#"
        use /std/{Nat, List, Io, Proc, Box, print}
        induct Tag: (Io({})) -> Type | tag(d: Io({})): (d) end
        let after(x: Nat, d: Io({})) -> Io({}) => d;
        let keep(g: () -> Nat) -> Nat => 1;
        let ask(@d: Io({}), f: (Io({})) -> Nat, _: (Nat) -> Tag(d)) -> Nat => f(d);
        let pick(f: (Io({})) -> Nat, b: Box(Nat)) -> Nat =>
            let n: Nat = ask(f, (x) => Tag/tag(after(x, Box/set(b, 1)))) + keep(() => n);
            n;
        let main() -> Io({}) =>
            let f: (Io({})) -> Nat = match List/length(Proc/args()!) | 0 => (_) => 4 | _ => (_) => 5 end;
            let b = Box/new(@Nat, 0)!;
            let n = pick(f, b);
            print(Nat/to_str(n * 10 + Box/get(b)!));
        main()
        "#;

    assert_eq!(run(source), b"50");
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
