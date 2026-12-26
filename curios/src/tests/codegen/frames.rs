//! Frames on the heap: a program whose recursions run on their twins answers what the same program answers with every call native, whether the budget admits each call or refuses every one.

use {
    curios_common::fill,
    curios_cps::{Atom, Callee, Edge, FrameOp, IntrinsicCall, Literal, Module, Node, NodeId},
    curios_module::RootSource,
    curios_native::{Compiled, ForeignBindings, test_support::*},
    curios_num::Natural,
    curios_pipeline::{Judging, Stage, compile_with_prelude},
    curios_surface::Entrypoint,
    curios_wasm::{Names, to_bytes},
};

/// The module `source` is emitted from, its recursions on the heap, and the one it would be emitted from with every call native: its lowering optimized and rebuilt as the pipeline does, but kept off the heap.
fn modules(source: &str) -> (Module, Module) {
    let entrypoint = source.parse::<Entrypoint>().expect("fixture parses");
    let (mut lowered, mut emitted) = (None, None);
    compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| match stage {
            Stage::Cps(module) => lowered = Some(module.clone()),
            Stage::CpsOptm(module) => emitted = Some(module.clone()),
            _ => {}
        },
    )
    .expect("fixture compiles");
    let mut native = lowered.expect("the pipeline observes cps");
    curios_cps::optimize(&mut native);
    curios_cps::rebuild_in_place(&mut native);
    (emitted.expect("the pipeline observes cps-optm"), native)
}

/// `module` with every call the budget guards refused it, so each goes to the heap and everything below it runs there.
fn refused(module: &Module) -> Module {
    let mut refused = module.clone();
    let enters: Vec<_> = refused
        .live_nodes()
        .filter_map(|(id, node)| match node {
            Node::Intrinsic {
                op: IntrinsicCall::Frame(FrameOp::Enter { .. }),
                return_to,
                ..
            } => Some((id, *return_to)),
            _ => None,
        })
        .collect();
    assert!(!enters.is_empty(), "the program guards no call:\n{module}");
    for (id, chosen) in enters {
        refused.remove_node(id);
        refused.define_node(
            id,
            Node::ApplyCont(Edge {
                target: chosen,
                args: vec![Atom::Literal(Literal::Nat(Natural::zero()))],
            }),
        );
    }
    refused
}

/// What `module` exits with and prints, given `n` as its first argument.
fn run(module: &Module, n: &str) -> (u8, Vec<u8>) {
    let (wasm, foreigns) = curios_emit::into_wasm(module, module.entry_suspension());
    let engine = test_engine();
    let code = curios_cranelift::compile(
        engine,
        &to_bytes(&wasm, Names::Written).expect("the module keeps to its engines' limits"),
    )
    .expect("the module validates");
    let (host, io) = MockHost::builder().args(["program", n]).build();
    let status = Compiled::of(code, foreigns)
        .run(host, ForeignBindings::empty())
        .expect("the program runs");
    (status, io.output())
}

/// A program reading `n` from its first argument and printing `result`, under `definitions`.
fn program(definitions: &str, result: &str) -> String {
    fill!(
        r#"
        use /std/{Str, Nat, List, Option, Result, Io, Proc, Fmt}
        use /std/Io/{Try}
        ${definitions}
        let execute() -> Try(Str, {}) =>
            let arguments = Proc/args()!;
            let bytes = Option/to_result(List/first(arguments), "no input")!;
            let s = Result/map_failure(Str/try_of_bytes(bytes), (_) => "invalid utf-8")!;
            let n = Option/to_result(Nat/try_of_str(Str/trim(s)), "bad input")!;
            let _ = Fmt/print("%\n")(${result})!;
            Try/pure(());
        execute()
        "#,
        definitions,
        result,
    )
}

/// Each recursion a twin is written for, by the shape that reaches its own part of the rewrite: a frame kept under a constructor, an answer the call's own result feeds, two members calling each other, a first call of two whose answer waits on the second, an answer handed back as a constructor's fields, a list map whose mapper is the recursion, a closure no analysis resolves, a recursion defined within another, a value written in place past two calls, and a mapper that changes what its caller still names. Last is what each answers a million deep, by its own arithmetic.
const RECURSIONS: [(&str, &str, &str, &str); 10] = [
    (
        "a chain built under a constructor",
        r#"
        induct Chain: Type
        | stop()
        | link(Nat, Chain)
        end
        let build(n: Nat) -> Chain =>
            match n | 0 => Chain/stop() | m + 1 => Chain/link(n, build(m)) end;
        let total(c: Chain) -> Nat =>
            match c | stop() => 0 | link(x, rest) => x + total(rest) end;
        "#,
        "total(build(n))",
        "500000500000",
    ),
    (
        "an affine step on the call's own answer",
        r#"
        let step(n: Nat) -> Nat =>
            match n | 0 => 0 | m + 1 => (step(m) * 3 + 1) % 1000003 end;
        "#,
        "step(n)",
        "111111",
    ),
    (
        "two members calling each other",
        r#"
        let ping(n: Nat) -> Nat =>
            match n | 0 => 0 | m + 1 => (pong(m) * 3 + 1) % 1000003 end;
        let pong(n: Nat) -> Nat =>
            match n | 0 => 1 | m + 1 => (ping(m) * 5 + 2) % 1000003 end;
        "#,
        "ping(n)",
        "266667",
    ),
    (
        "a degenerate tree read by two calls a node",
        r#"
        induct Tree: Type
        | leaf()
        | node(Tree, Tree)
        end
        let grow(n: Nat) -> Tree =>
            match n | 0 => Tree/leaf() | m + 1 => Tree/node(grow(m), Tree/leaf()) end;
        let depth(t: Tree) -> Nat =>
            match t | leaf() => 0 | node(l, r) => Nat/max(depth(l), depth(r)) + 1 end;
        "#,
        "depth(grow(n))",
        "1000000",
    ),
    (
        "a pair read apart at every level",
        r#"
        induct Pair: Type
        | pair(Nat, Nat)
        end
        let walk(n: Nat) -> Pair =>
            match n
            | 0 => Pair/pair(0, 1)
            | m + 1 => match walk(m) | pair(a, b) => Pair/pair(b, (a + b) % 1000003) end
            end;
        let first(p: Pair) -> Nat => match p | pair(a, _) => a end;
        "#,
        "first(walk(n))",
        "3",
    ),
    (
        "a tree read through a map of its children",
        r#"
        induct Rose: Type
        | rose(Nat, List(Rose))
        end
        let grow(n: Nat) -> Rose =>
            match n | 0 => Rose/rose(0, []) | m + 1 => Rose/rose(n, [grow(m)]) end;
        let sum(l: List(Nat)) -> Nat =>
            match l | [] => 0 | [x, ..rest] => x + sum(rest) end;
        let total(r: Rose) -> Nat =>
            match r | rose(x, children) => (x + sum(List/map(children, total))) % 1000003 end;
        "#,
        "total(grow(n))",
        "3",
    ),
    (
        "a call through a closure picked from a list",
        r#"
        let call(gs: List((Nat) -> Nat), i: Nat, n: Nat) -> Nat =>
            match List/try_get(gs, i) | some(g) => g(n) | none() => n end;
        let down(n: Nat) -> Nat =>
            match n
            | 0 => 0
            | m + 1 => (call([(x: Nat) => x, down], 1 - n % 2 + n % 2, m) * 3 + 1) % 1000003
            end;
        "#,
        "down(n)",
        "111111",
    ),
    (
        "a recursion defined within a recursion",
        r#"
        let inner(n: Nat, m: Nat) -> Nat =>
            match m | 0 => n | j + 1 => (inner(n, j) * 3 + 1) % 1000003 end;
        let outer(n: Nat) -> Nat =>
            match n | 0 => 0 | k + 1 => (outer(k) + inner(n, n % 7)) % 1000003 end;
        "#,
        "outer(n)",
        "571106",
    ),
    (
        "a tree written in place past two calls",
        r#"
        induct Tree: Type
        | leaf()
        | node(Nat, Tree, Tree)
        end
        let grow(n: Nat) -> Tree =>
            match n | 0 => Tree/leaf() | m + 1 => Tree/node(n, grow(m), Tree/leaf()) end;
        let lift(t: Tree) -> Tree =>
            match t | leaf() => Tree/leaf() | node(x, l, r) => Tree/node(x + 1, lift(l), lift(r)) end;
        let total(t: Tree) -> Nat =>
            match t | leaf() => 0 | node(x, l, r) => x + total(l) + total(r) end;
        "#,
        "total(lift(grow(n)))",
        "500001500000",
    ),
    (
        "a mapper changing what its caller still names",
        r#"
        induct Tree: Type
        | leaf()
        | node(Nat, Tree, Tree)
        end
        let grow(n: Nat) -> Tree =>
            match n | 0 => Tree/leaf() | m + 1 => Tree/node(n, grow(m), Tree/leaf()) end;
        let lift(t: Tree) -> Tree =>
            match t | leaf() => Tree/leaf() | node(x, l, r) => Tree/node(x + 1, lift(l), lift(r)) end;
        let total(t: Tree) -> Nat =>
            match t | leaf() => 0 | node(x, l, r) => x + total(l) + total(r) end;
        let sum(l: List(Nat)) -> Nat =>
            match l | [] => 0 | [x, ..rest] => x + sum(rest) end;
        let walk(n: Nat) -> Nat =>
            match n
            | 0 => 0
            | m + 1 =>
                let held = grow(n % 2 + 1);
                let got = List/map([m], (k: Nat) => total(lift(held)) + walk(k));
                sum(got) + total(held)
            end;
        "#,
        "walk(n)",
        "5500000",
    ),
];

/// The nodes a function's body holds from `body`, its continuations' included and the functions defined within it left out.
fn own_nodes(module: &Module, body: NodeId) -> Vec<NodeId> {
    let mut nodes = Vec::new();
    let mut work = vec![body];
    while let Some(node) = work.pop() {
        nodes.push(node);
        match module.node(node) {
            Some(Node::LetValue { next, .. } | Node::LetIntrinsic { next, .. }) => work.push(*next),
            Some(Node::LetFun { body, .. }) => work.push(*body),
            Some(Node::LetCont {
                continuations,
                body,
            }) => {
                work.push(*body);
                work.extend(
                    continuations
                        .iter()
                        .filter_map(|continuation| module.continuation(*continuation))
                        .map(|continuation| continuation.body),
                );
            }
            _ => {}
        }
    }
    nodes
}

/// Every recursion a million calls deep answers what its arithmetic gives, on a guest stack a million native frames do not fit in: past the budget's few thousand frames the rest runs on the heap.
#[test]
fn every_recursion_a_million_deep_answers_past_the_budget() {
    for (shape, definitions, result, answer) in RECURSIONS {
        let (heap, _) = modules(&program(definitions, result));
        assert_eq!(
            run(&heap, "1000000"),
            (0, format!("{answer}\n").into_bytes()),
            "{shape} must answer a million deep"
        );
    }
}

/// Every call a function makes of itself that keeps a frame, outside the twins that run past the budget, asks the budget: it resumes where the weight is handed back. A recursion defined within another is guarded where it is copied into the outer one's twin, as where it stands.
#[test]
fn every_native_call_a_recursion_makes_of_itself_asks_the_budget() {
    let (definitions, result) = RECURSIONS
        .iter()
        .find(|(shape, _, _, _)| *shape == "a recursion defined within a recursion")
        .map(|(_, definitions, result, _)| (*definitions, *result))
        .expect("the fixture is among the recursions");
    let (heap, _) = modules(&program(definitions, result));
    for (function, definition) in heap.live_functions() {
        if definition
            .debug_name
            .as_deref()
            .is_some_and(|name| name.starts_with("heap/"))
        {
            continue;
        }
        for node in own_nodes(&heap, definition.body) {
            let Some(Node::ApplyFun {
                callee: Callee::Known(callee),
                return_to,
                ..
            }) = heap.node(node)
            else {
                continue;
            };
            if *callee != function || *return_to == definition.return_cont {
                continue;
            }
            let resumed = heap
                .continuation(*return_to)
                .map(|resume| heap.node(resume.body));
            assert!(
                matches!(
                    resumed,
                    Some(Some(Node::LetCont { body, .. }))
                        if matches!(heap.node(*body), Some(Node::Intrinsic { op: IntrinsicCall::Frame(FrameOp::Leave { .. }), .. }))
                ),
                "{function} calls itself natively past the budget:\n{heap}"
            );
        }
    }
}

#[test]
fn every_recursion_answers_under_the_budget_and_past_it_what_it_answers_natively() {
    for (shape, definitions, result, _) in RECURSIONS {
        let (heap, native) = modules(&program(definitions, result));
        assert!(
            heap.live_functions()
                .any(|(function, _)| heap.twin(function).is_some()),
            "{shape} must run on a twin:\n{heap}"
        );
        // A function a guard stands in is on a cycle, so a closure of it has a twin to enter from the heap; one without would run natively there, frame upon frame.
        for (function, definition) in heap.live_functions() {
            let guarded = own_nodes(&heap, definition.body).into_iter().any(|node| {
                matches!(
                    heap.node(node),
                    Some(Node::Intrinsic {
                        op: IntrinsicCall::Frame(FrameOp::Enter { .. }),
                        ..
                    })
                )
            });
            assert!(
                !guarded
                    || heap
                        .twin(function)
                        .is_some_and(|twin| heap.function(twin).is_some()),
                "{shape}: {function} is guarded and has no twin:\n{heap}"
            );
        }
        let answer = run(&native, "2000");
        assert_eq!(
            run(&heap, "2000"),
            answer,
            "{shape} must answer alike under the budget"
        );
        assert_eq!(
            run(&refused(&heap), "2000"),
            answer,
            "{shape} must answer alike on the heap"
        );
    }
}

/// A recursion for each arity from one to `arities`, each calling itself through a closure of that many parameters picked out of a list at an index only a run decides, and the sum of what they answer: each is `n`.
fn arities(arities: usize) -> String {
    let recursions = (1..=arities).map(|arity| {
        let arrow = vec!["Nat"; arity].join(", ");
        let params = (0..arity)
            .map(|index| format!("x{index}: Nat"))
            .collect::<Vec<_>>()
            .join(", ");
        let args = vec!["n"; arity].join(", ");
        fill!(
            r#"
            let call${arity}(gs: List((${arrow}) -> Nat), i: Nat, n: Nat) -> Nat =>
                match List/try_get(gs, i) | some(g) => g(${args}) | none() => n end;
            let down${arity}(n: Nat) -> Nat =>
                match n
                | 0 => 0
                | m + 1 => call${arity}([(${params}) => x0, (${params}) => down${arity}(x0) + 1], 1 - m % 2 + m % 2, m)
                end;
            "#,
            arity,
            arrow,
            params,
            args,
        )
    });
    let total = (1..=arities)
        .map(|arity| format!("down{arity}(n)"))
        .collect::<Vec<_>>()
        .join(" + ");

    program(&recursions.collect::<String>(), &total)
}

/// A recursion through a closure calls it from a table of its arity natively and from another on the heap, so sixty arities are a hundred and twenty tables where an engine takes a hundred: the widest share one, and the program answers what its arithmetic gives on either side.
#[test]
fn closures_of_more_arities_than_an_engine_has_tables_for_answer_alike_on_the_heap() {
    for (count, tables) in [(40, 82), (60, 100)] {
        let (heap, _) = modules(&arities(count));
        let (wasm, _) = curios_emit::into_wasm(&heap, heap.entry_suspension());
        let declared = wasm
            .to_string()
            .lines()
            .filter(|line| line.trim_start().starts_with("(table $"))
            .count();
        assert_eq!(declared, tables, "{count} arities");

        let answer = (0, format!("{}\n", count * 50).into_bytes());
        assert_eq!(run(&heap, "50"), answer, "{count} arities under the budget");
        assert_eq!(
            run(&refused(&heap), "50"),
            answer,
            "{count} arities on the heap"
        );
    }
}

/// A program whose `down` calls itself through `depth` closures, each defined within the one before it and each called out of a list at an index only a run decides, as the closure of `RECURSIONS` is: every closure is a member of `down`'s cycle, and stands as deep within it as it is defined.
fn nesting(depth: usize) -> String {
    let mut body = format!("down(x{depth})");
    for level in (1..=depth).rev() {
        let outer = match level {
            1 => "m".to_string(),
            level => format!("x{}", level - 1),
        };
        body = format!(
            "call([(z: Nat) => z, (x{level}: Nat) => {body} + 1], 1 - {outer} % 2 + {outer} % 2, {outer})"
        );
    }
    fill!(
        r#"
        let call(gs: List((Nat) -> Nat), i: Nat, n: Nat) -> Nat =>
            match List/try_get(gs, i) | some(g) => g(n) | none() => n end;
        let down(n: Nat) -> Nat =>
            match n | 0 => 0 | m + 1 => ${body} % 1000003 end;
        "#,
        body,
    )
}

/// A twin copies its function's own body and shares what that body defines, so what the frame bound adds grows with what it is handed: closures on a cycle nested twice as deep are at most twice the module, where a twin copying what its function defines would double it a level.
#[test]
fn a_recursion_through_closures_nested_twice_as_deep_is_bounded_to_at_most_twice_the_module() {
    let bounded = |depth: usize| {
        modules(&program(&nesting(depth), "down(n)"))
            .0
            .live_nodes()
            .count()
    };
    let (five, ten) = (bounded(5), bounded(10));

    assert!(
        ten <= 2 * five,
        "ten levels are bounded to {ten} nodes, five to {five}"
    );
}
