//! Loops that stay linear, and the values they carry through storage and retrieval.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_cps::{Atom, Intrinsic, Literal, Node, ValueExpr},
    curios_native::test_support::*,
    curios_num::Natural,
    std::collections::BTreeSet,
};

// Erasure aliases a non-variable scrutinee before projecting, which matters for code size and is unobservable at run time: a scrutinee that type-checks is pure, since `Io` has no eliminator (`effects::an_io_scrutinee_is_refused` holds that half), so re-erasing one changes nothing a program sees. `tests::codegen` is where a claim about emitted shape belongs.

#[test]
fn accumulation_loops_are_linear_by_construction() {
    // The rope representation's whole promise: a naive packed-concatenation accumulation loop is O(n) with no optimizer recognition anywhere — each step past a short run is one node allocation, and the single read at the end forces once. A representation copying the accumulator per step would be Θ(n²), minutes at this count where the loop takes milliseconds, so a regression fails on the suite's patience. The final slice + print also pins the force → memo → host-write path end to end.
    //
    // **This is the direct spelling.** `Bytes/slice` states `10 <= Bytes/length(b)`, a *decided* proposition, so `built` stands in a type and the compiler runs the whole accumulation at elaboration — a closed evaluation the machine affords inside the default budget. The test therefore proves both halves at once: the type level evaluates a twenty-five-thousand-step closed fold without a frame row, and the emitted program runs the same loop over the rope in linear time. `tests::numeric`'s `a_bound_behind_a_parameter_evaluates_nothing` holds the opaque spelling, as the proof that opacity computes nothing.
    //
    // **The count is 25 000 because the spelling makes elaboration run the loop too**, at a measured ~160 units an iteration across the two checkers — four million units at this count, which keeps the test seconds while leaving a quadratic regression minutes.
    //
    // The design this follows from is `documentation/design/arithmetic/a-bound-is-stated-in-a-decided-proposition-and-discharged-by-reduction.md`.
    assert_eq!(
        run(r#"
        use /std/{Bytes, Nat, Str, Io, Proc}
        def go(i : Nat, acc : Bytes) -> Bytes =>
            match i
            | 0 => acc
            | k + 1 => go(k, 0x[..acc, ..Str/to_bytes("0123456789")])
            end;
        def entry() -> /std/Io({}) =>
            let built = go(25000, 0x[]);
            let head = Bytes/slice(built, 0, 10);
            let _ = Io/Try/run(Io/write(Proc/stdout, head))!;
            let _ = /std/print(Nat/to_str(Bytes/length(built)))!;
            /std/Io/pure(());
        entry()
        "#),
        b"0123456789250000"
    );
}

#[test]
fn peel_loops_are_linear_by_construction() {
    // The window (`view`) shape's whole promise, the consumption-side mirror of `accumulation_loops_are_linear_by_construction`: a naive head/tail peel over 100k bytes is O(n) with no optimizer recognition anywhere — the first read forces once, then every tail is an O(1) collapsed window and every head an O(1) read-through. The tail escapes through a fresh `Box` each step, so no compile-time pass can rescue it: a copying slice would be Θ(n²) and fail on the timeout.
    assert_eq!(
        run(r#"
        use /std/{Byte, Bytes, Nat, Str, Box, Io}
        def build(i : Nat, acc : Bytes) -> Bytes =>
            match i
            | 0 => acc
            | k + 1 => build(k, 0x[..acc, ..Str/to_bytes("0123456789")])
            end;
        def drain(c: Box(Bytes), fuel : Nat, acc : Nat) -> Io(Nat) =>
            match fuel
            | 0 => Io/pure(acc)
            | f + 1 =>
                match Box/get(c)!
                | 0x[] => Io/pure(acc)
                | 0x[h, ..t] =>
                    let next = Box/new(t)!;
                    drain(next, f, acc + (Byte/to_nat(h) - 48))
                end
            end;
        def entry() -> /std/Io({}) =>
            let built = build(10000, 0x[]);
            let c = Box/new(built)!;
            let total = drain(c, Bytes/length(built) + 1, 0)!;
            let _ = /std/print(Nat/to_str(total))!;
            /std/Io/pure(());
        entry()
        "#),
        b"450000"
    );
}

#[test]
fn a_collapsed_wrapper_survives_storage_and_retrieval() {
    // The collapsed encoding end to end, at rest — the case no call-pattern specializer reaches: single-constructor wrapper values stored in a `List` and read back, a two-payload constructor riding an untagged tuple, and a nullary one riding the `Nat` zero. Every payload is runtime-tainted through stdin so nothing folds at compile time, and the printed sum proves each value round-tripped through its collapsed representation.
    let (system, io) = MockHost::builder().stdin_lines(["3"]).build();
    run_text(
        r#"
        use /std/{Str, Nat, Option, List, Io}
        induct Meters : Type
        | m(Nat)
        end
        induct Both : Type
        | both(Nat, Meters)
        end
        induct Only : Type
        | only()
        end
        def entry() -> /std/Io({}) =>
            let standard_input = /std/Io/Reader/new(/std/Proc/stdin)!;
            let input = /std/Result/unwrap_or(/std/Io/Try/run(/std/Io/Reader/line(standard_input))!, /std/Option/none());
            match input
            | some(bytes) =>
                match Str/try_of_bytes(bytes)
                | success(s) =>
                    match Nat/try_of_str(Str/trim(s))
                    | some(d) =>
                        let stored : List(Meters) = [Meters/m(d), Meters/m(d + 1)];
                        let sum = List/fold(stored, 0, (x, acc) =>
                            match x
                            | m(n) => acc + n
                            end);
                        let extra =
                            match Both/both(d + 2, Meters/m(d + 3))
                            | both(a, w) =>
                                match w
                                | m(n) => a + n
                                end
                            end;
                        let z =
                            match Only/only()
                            | only() => d
                            end;
                        /std/print(Nat/to_str(sum + extra + z))
                    | none() => /std/print("bad input")
                    end
                | failure(_) => /std/print("bad utf8")
                end
            | none() => /std/print("no input")
            end;
        entry()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output().to_vec(), b"21");
}

#[test]
fn an_immediate_leaf_tree_builds_and_sums_at_runtime() {
    // The immediate encoding end to end: leaves ride bare i31 payloads, nodes stay tagged rows, and the match's kind test reunites them — over a runtime-tainted depth so the tree is genuinely built and walked in emitted code. Depth 4 numbers its 31 nodes 1..31, so the sum prints 496.
    let (system, io) = MockHost::builder().stdin_lines(["4"]).build();
    run_text(
        r#"
        use /std/{Str, Nat, Option, Io}
        induct Tree : Type
        | leaf(Nat)
        | node(Nat, Tree, Tree)
        end
        def build(d : Nat, v : Nat) -> Tree =>
            match d
            | 0 => Tree/leaf(v)
            | dp + 1 => Tree/node(v, build(dp, v * 2), build(dp, v * 2 + 1))
            end;
        def sum(t : Tree) -> Nat =>
            match t
            | leaf(n) => n % 1000003
            | node(n, l, r) => (n + sum(l) + sum(r)) % 1000003
            end;
        def entry() -> /std/Io({}) =>
            let standard_input = /std/Io/Reader/new(/std/Proc/stdin)!;
            let input = /std/Result/unwrap_or(/std/Io/Try/run(/std/Io/Reader/line(standard_input))!, /std/Option/none());
            match input
            | some(bytes) =>
                match Str/try_of_bytes(bytes)
                | success(s) =>
                    match Nat/try_of_str(Str/trim(s))
                    | some(d) => /std/print(Nat/to_str(sum(build(d, 1))))
                    | none() => /std/print("bad input")
                    end
                | failure(_) => /std/print("bad utf8")
                end
            | none() => /std/print("no input")
            end;
        entry()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output().to_vec(), b"496");
}

/// Narrowed through `try_to_nat` because the subject *is* a NaN on one edge — the fixture unwraps against `+nan.0` deliberately — so `NonNeg` is undischargeable by construction rather than by cost, and the deciding pair is the only correct shape. (`flt_of_str_returns_option` is the other side of that line: its subject is computed but always a number, so it takes the bounded form.)
///
/// An `Option(Flt)` built in a bind's continuation, unwrapped against `+nan.0`, is a shape that would run the CPS fixpoint to its 1024-round backstop: the NaN default rides a switch edge, and were `curios_cps::Literal::Flt` compared under IEEE equality, `forward_continuations` would read that untouched edge as rewritten on every round. The literal compares bitwise, and this program keeps the fixpoint's convergence on a NaN-carrying edge asserted end-to-end rather than only at the pass.
#[test]
fn a_nan_default_on_a_runtime_option_converges() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Flt, Str, List, Option}
        def entry() -> /std/Io({}) =>
            let taint = List/length(/std/Proc/args()!) + 3;
            let f(s : Str) -> Option(Flt) =>
                let n = Nat/try_of_str(s)!;
                Option/some(Flt/of_nat(n));
            /std/print(Nat/to_str(
                Option/unwrap_or(Flt/try_to_nat(Option/unwrap_or(f(Nat/to_str(taint)), +nan.0)), 0)));
        entry()
        "#),
        b"3"
    );
}

/// Effect hugging: a deep closed computation beside a host effect collapses to a constant while the effect stays, in order — emergent from ANF plus the effect contract, no dedicated pass.
#[test]
fn arena_pure_computation_hugs_a_host_effect() {
    let source = r#"
        use /std/{Nat, Str, Io}
        def triangle(n : Nat) -> Nat =>
            match n
            | 0 => 0
            | p + 1 => n + triangle(p)
            end;
        def entry() -> /std/Io({}) =>
            let before = /std/print("a")!;
            let pure = triangle(100);
            let after = /std/print(Nat/to_str(pure))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"a5050".to_vec());

    let cps_optm = cps_optm(source);
    assert!(
        !cps_optm.contains("triangle"),
        "the closed recursion must collapse to its constant around the effects:\n{}",
        &cps_optm[..cps_optm.len().min(4000)]
    );
}

/// The worker/wrapper gate: a monoid-deferred recursion (`count(t) + 1`) is a loop — the rebase threads the deferred addition into a tail accumulator — so it runs at depth with no frame an element. The depth alone no longer tells it from a recursion left as written, which a program's stack now holds, so the worker is looked for by name in the optimized program.
#[test]
fn arena_deferred_context_recursion_is_stack_safe_at_depth() {
    let program = |depth: u32| {
        fill!(
            r#"
        use /std/{Nat, Str, Bytes, Io}
        def count(b : Bytes) -> Nat =>
            match b
            | 0x[] => 0
            | 0x[h, ..t] => count(t) + 1
            end;
        def build(n : Nat, acc : Bytes) -> Bytes =>
            match n
            | 0 => acc
            | p + 1 => build(p, 0x[0x61, ..acc])
            end;
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(count(build(${depth}, 0x[]))))!;
            /std/Io/pure(());
        entry()
        "#,
            depth
        )
    };

    assert_eq!(run(&program(1_000)), b"1000".to_vec());
    assert_eq!(
        run(&program(60_000)),
        b"60000".to_vec(),
        "the rebased recursion must not overflow at depth"
    );

    let cps_optm = cps_optm(&program(60_000));
    assert!(
        cps_optm.contains("/count@w("),
        "the deferred recursion must be the rebase's worker, a loop over an accumulator:\n{}",
        &cps_optm[..cps_optm.len().min(4000)]
    );
}

/// A span builds its answer once, where its walk stops: what a step's recursion returns to constructs nothing, so no step rebuilds the answer of the one after it and a character passed keeps no frame. A walk that restates its proof around its recursion erases to that rebuild, a pair a character under a frame a character, and a program's stack holds the depth, so the shape is looked for and not the depth, as the worker is above. Where the function running the walk defines its step, the step is a loop of that function, contified into it, whose turns hand on by jumps that return to nothing; it is found by what a turn computes, the predicate's comparison with the newline. The text is read from standard input, or the closed walk would be evaluated where the program is compiled.
#[test]
fn a_span_builds_its_answer_where_its_walk_stops() {
    let module = cps_optm_module(
        r#"
        use /std/{Str, Nat, Char, Option, Result, Io}
        use /std/Str/{At}
        def entry() -> /std/Io({}) =>
            let standard_input = /std/Io/Reader/new(/std/Proc/stdin)!;
            let input = /std/Result/unwrap_or(/std/Io/Try/run(/std/Io/Reader/line(standard_input))!, /std/Option/none());
            match input
            | some(bytes) =>
                match Str/try_of_bytes(bytes)
                | success(s) =>
                    let run = Str/span(s, At/start(s), (c) => Char/to_nat(c) != 10);
                    /std/print(Nat/to_str(run.past.offset))
                | failure(_) => /std/print("invalid utf-8")
                end
            | none() => /std/print("no input")
            end;
        entry()
        "#,
    );

    // The walk recurs by calling what its step is handed, which the library names `again`: a call through that closure while the call handing it is shared, and a known call once that call is copied in place, as `curios-cps` copies a callee into a call that hands it a known function it applies. So every call the span's own step makes is looked at, whatever it calls: the functions the library names after `span`, followed through the continuations they hold.
    let steps = module
        .live_functions()
        .filter(|(_, function)| {
            function
                .debug_name
                .as_deref()
                .is_some_and(|name| name.starts_with("/std/Str/span"))
        })
        .map(|(_, function)| function.body)
        .collect::<Vec<_>>();
    // A loop whose turn compares a character with the newline and jumps back to itself: the walk, where it is contified.
    let newline = Atom::Literal(Literal::Nat(Natural::from(10u32)));
    let loops =
        module
            .live_continuations()
            .filter(|(id, continuation)| {
                let mut pending = vec![continuation.body];
                let mut seen = BTreeSet::new();
                let (mut compares, mut repeats) = (false, false);
                while let Some(node) = pending.pop() {
                    if !seen.insert(node) {
                        continue;
                    }
                    match module.node(node).expect("a body's node is live") {
                        Node::LetValue { next, .. } => pending.push(*next),
                        Node::LetIntrinsic { op, args, next, .. } => {
                            compares |= *op == Intrinsic::NatEql && args.contains(&newline);
                            pending.push(*next);
                        }
                        Node::LetCont {
                            continuations,
                            body,
                        } => {
                            pending.push(*body);
                            pending.extend(continuations.iter().map(|continuation| {
                                module.continuation(*continuation).unwrap().body
                            }));
                        }
                        Node::ApplyCont(edge) => repeats |= edge.target == *id,
                        Node::Switch { cases, default, .. } => {
                            repeats |= cases.values().chain(default).any(|edge| edge.target == *id);
                        }
                        _ => {}
                    }
                }
                compares && repeats
            })
            .map(|(_, continuation)| continuation.body)
            .collect::<Vec<_>>();
    let looped = !loops.is_empty();
    let mut pending = steps.into_iter().chain(loops).collect::<Vec<_>>();
    let mut seen = BTreeSet::new();
    let mut calls = 0;
    while let Some(id) = pending.pop() {
        if !seen.insert(id) {
            continue;
        }
        match module.node(id).expect("a body's node is live") {
            Node::LetValue { next, .. } | Node::LetIntrinsic { next, .. } => pending.push(*next),
            Node::LetFun { body, .. } => pending.push(*body),
            Node::LetCont {
                continuations,
                body,
            } => {
                pending.push(*body);
                pending.extend(
                    continuations
                        .iter()
                        .map(|continuation| module.continuation(*continuation).unwrap().body),
                );
            }
            Node::ApplyFun { return_to, .. } => {
                calls += 1;
                // The bindings the call returns to, in a line: a return continuation has none.
                let mut next = module
                    .continuation(*return_to)
                    .map(|continuation| continuation.body);
                while let Some(id) = next {
                    next = match module.node(id).expect("a continuation's body is live") {
                        Node::LetValue {
                            value: ValueExpr::Tuple(_) | ValueExpr::Row(..) | ValueExpr::List(_),
                            ..
                        } => panic!("a step of the span builds a value after a call:\n{module}"),
                        Node::LetValue { next, .. } | Node::LetIntrinsic { next, .. } => {
                            Some(*next)
                        }
                        _ => None,
                    };
                }
            }
            _ => {}
        }
    }
    assert!(
        calls > 0 || looped,
        "the walk recurs through a call its step makes, or is a loop:\n{module}"
    );
}

/// A recursion as deep as its data runs: a chain built under a constructor, which no monoid closes, and an `Io` walk that binds its tail, each a frame an element. `curios-native`'s README, "A module runs on a stack of its own", is the decision.
#[test]
fn a_recursion_as_deep_as_its_data_runs() {
    assert_eq!(
        run(r#"
        use /std/{Nat, List, Str, Io}
        induct Chain: Type
        | stop()
        | link(Chain)
        end
        def build(n: Nat) -> Chain =>
            match n | 0 => Chain/stop() | k + 1 => Chain/link(build(k)) end;
        def length(c: Chain) -> Nat =>
            match c | stop() => 0 | link(rest) => length(rest) + 1 end;
        def entry() -> /std/Io({}) =>
            let walked = List/traverse(List/range(0, 100000), (n: Nat) => Io/pure(n + 1))!;
            let _ = /std/print(Nat/to_str(length(build(100000))))!;
            let _ = /std/print(" ")!;
            let _ = /std/print(Nat/to_str(List/length(walked)))!;
            /std/Io/pure(());
        entry()
        "#),
        b"100000 100000".to_vec()
    );
}

/// A sequence built under its own recursion is a loop: the rebase threads what each step puts around the recursion's answer, `[h, ..take_while(t, pred)]`'s `h` among them, through an accumulator, as it threads `count(t) + 1`'s `1`. A program's stack holds the depth either way, so each builder's worker is looked for by name in the optimized program, beside the answers at depth.
#[test]
fn a_sequence_built_under_its_recursion_is_a_loop() {
    let source = r#"
        use /std/{Nat, List, Str, Bytes, Io}
        def twice(n: Nat) -> Str =>
            match n | 0 => "" | k + 1 => Str/concat("ab", twice(k)) end;
        def entry() -> /std/Io({}) =>
            let numbers = List/range(0, 100000);
            let pairs = List/zip(numbers, numbers);
            let below = List/take_while(numbers, (n: Nat) => n < 100000);
            let same = List/eql(numbers, below);
            let bytes = Bytes/of_nat(List/length(pairs));
            let _ = /std/print(Nat/to_str(List/length(pairs)))!;
            let _ = /std/print(match same | true => " same " | false => " differ " end)!;
            let _ = /std/print(Nat/to_str(Bytes/length(bytes)))!;
            let _ = /std/print(" ")!;
            let _ = /std/print(Nat/to_str(Bytes/length(Str/to_bytes(twice(100000)))))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"100000 same 3 200000".to_vec());

    let cps_optm = cps_optm(source);
    for worker in [
        "/std/List/take_while@w(",
        "/std/List/zip@w(",
        "/std/List/range_from@w(",
        "/std/Bytes/from@w(",
        "/twice@w(",
    ] {
        assert!(
            cps_optm.contains(worker),
            "{worker} must be its builder's worker, a loop over an accumulator:\n{}",
            &cps_optm[..cps_optm.len().min(4000)]
        );
    }
}

/// A program whose live set outgrows the heap its store states stops on the engine's refusal to grow it: the bound is one a program meets, as the stack's is. Met here at sixty-four mebibytes, where a program has four gibibytes, by a list of eight million naturals the program holds whole, which that bound refuses and the engine's own would take; the list is built under a cons, which the monoid rebase threads, so the build keeps no frame and only the heap can stop it.
#[test]
fn a_live_set_past_the_heap_it_was_given_stops_on_the_engines_refusal() {
    let compiled = compile(
        r#"
        use /std/{Nat, List, Io}
        def build(n: Nat) -> List(Nat) =>
            match n | 0 => [] | m + 1 => [n, ..build(m)] end;
        def entry() -> /std/Io({}) =>
            let first = match build(8000000) | [] => 0 | [n, .._] => n end;
            let _ = /std/print(Nat/to_str(first))!;
            /std/Io/pure(());
        entry()
        "#,
    )
    .expect("the build compiles");
    let (system, _io) = MockHost::builder().build();
    let refusal = run_within_heap(&compiled, system, 64 << 20)
        .expect_err("a live set past the heap cannot be held")
        .to_string();

    assert_eq!(
        refusal, "heap exhausted: it needs more than 32 MiB, or than the machine gives",
        "half of the heap the program was given is what it holds"
    );
}

/// A number's decimal text is written without each digit's level holding its own number across the rest: twenty thousand digits under sixty-four mebibytes, where every level holding its number would hold some eighty megabytes at once. The exponent is read from the arguments, so no stage computes the text ahead of the run.
#[test]
fn a_numbers_text_holds_no_level_of_the_number_across_the_rest() {
    let compiled = compile(
        r#"
        use /std/{Nat, Str, List, Proc, Io}
        def entry() -> /std/Io({}) =>
            let arguments = Proc/args()!;
            let digits = Str/length(Nat/to_str(Nat/pow(10, List/length(arguments) * 20000)));
            let _ = /std/print(Nat/to_str(digits))!;
            /std/Io/pure(());
        entry()
        "#,
    )
    .expect("the text compiles");
    let (system, io) = MockHost::builder().args(["program", "argument"]).build();
    run_within_heap(&compiled, system, 64 << 20).expect("the text is written within the heap");

    assert_eq!(io.output(), b"20001");
}

/// A recursion past what the heap holds, keeping its frames, stops once the heap it was given is spent, on the engine's refusal to grow it: the frames past the budget are heap continuations ([`curios_cps::bound_frames`]), so the stack never decides how deep a recursion goes. The chain is built under a constructor, which no monoid closes, so the recursion keeps a frame a level. It has an end the heap never reaches: of a chain no case ends, what counts it is a loop that reads none of it, and the frames are kept for nobody.
#[test]
fn a_recursion_past_the_heap_stops_on_the_heap_it_was_given() {
    let compiled = compile(
        r#"
        use /std/{Nat, Str, Io}
        induct Chain: Type
        | stop()
        | link(Chain)
        end
        def forever(n: Nat) -> Chain =>
            match n == 1000000000
            | true => Chain/stop()
            | false => Chain/link(forever(n + 1))
            end;
        def length(c: Chain) -> Nat =>
            match c | stop() => 0 | link(rest) => length(rest) + 1 end;
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(length(forever(0))))!;
            /std/Io/pure(());
        entry()
        "#,
    )
    .expect("the recursion compiles");
    let (system, _io) = MockHost::builder().build();
    let refusal = run_within_heap(&compiled, system, 64 << 20)
        .expect_err("a chain the heap cannot hold is never counted")
        .to_string();

    assert!(
        refusal.starts_with("heap exhausted: "),
        "the program must stop on the engine's refusal to grow its heap: {refusal}"
    );
}

/// A list of more elements than one array may hold stops as any other the heap has no room for: the size alone refuses it, before the heap is asked, which is no fault of the compiler's. Doubled thirty times, its elements would be four gibibytes of references.
#[test]
fn a_list_past_one_allocation_stops_on_the_heap() {
    let compiled = compile(
        r#"
        use /std/{Nat, List, Io, Proc}
        def grow(n: Nat, l: List(Nat)) -> List(Nat) =>
            match n | 0 => l | k + 1 => grow(k, List/flatten([l, l])) end;
        def entry() -> /std/Io({}) =>
            let arguments = Proc/args()!;
            let l = grow(List/length(arguments) * 30, [1]);
            let _ = /std/print(Nat/to_str(List/fold(l, 0, (n, sum) => (sum + n) % 7)))!;
            /std/Io/pure(());
        entry()
        "#,
    )
    .expect("the list compiles");
    let (system, _io) = MockHost::builder().args(["program", "argument"]).build();
    let refusal = run_within_heap(&compiled, system, 64 << 20)
        .expect_err("a list past one allocation cannot be held")
        .to_string();

    assert!(
        refusal.starts_with("heap exhausted: "),
        "the program must stop on the heap it has not: {refusal}"
    );
}

/// Two recursions that only a proof ties together are each what they are alone: `every` adds to a conjunction what its own call answers, and `hue`, which calls nothing, answers a colour, a constructor of one shape with a truth value and of another type, so no conjunction is taken of it.
#[test]
fn recursions_a_proof_alone_ties_together_answer_as_each_does_alone() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Bool, Eq, List, Proc}
        pub induct Colour: pub Type
        | red()
        | green()
        | blue()
        end
        def both(a: Bool, b: Bool) -> Bool => match b | true => a | false => false end;
        def every(n: Nat, seen: Bool) -> Bool =>
            match n
            | 0 => true
            | k + 1 =>
                let _held: Eq()(hue(k), hue(k)) = Eq/refl();
                both(every(k, seen), seen)
            end;
        def hue(n: Nat) -> Colour =>
            match n
            | 0 => Colour/red()
            | k + 1 =>
                let _held: Eq()(every(k, true), every(k, true)) = Eq/refl();
                match k | 0 => Colour/green() | _ + 1 => Colour/blue() end
            end;
        def told(c: Colour) -> Nat => match c | red() => 0 | green() => 1 | blue() => 2 end;
        def entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!) + 2;
            let one = match every(n, true) | true => 1 | false => 0 end;
            /std/print(Nat/to_str(told(hue(n)) * 10 + one));
        entry()
        "#),
        b"21"
    );
}
