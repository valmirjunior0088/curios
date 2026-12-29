//! A loop contification made of a total recursion goes where nothing reads its answer and its body observes nothing, and stays where either fails.
use {
    curios_common::fill,
    curios_cps::Module,
    curios_pipeline::{Judging, Stage, compile_with_prelude},
    curios_surface::{Entrypoint, RootSource},
};

/// The module `source` is emitted from.
fn optimized(source: &str) -> Module {
    let entrypoint = source.parse::<Entrypoint>().expect("the fixture parses");
    let mut captured = None;
    compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| {
            if let Stage::CpsOptm(module) = stage {
                captured = Some(module.clone());
            }
        },
    )
    .expect("the fixture compiles");
    captured.expect("the pipeline observes cps-optm")
}

/// Whether anything `module` holds, a function or a continuation, is named `name`.
fn holds(module: &Module, name: &str) -> bool {
    module
        .live_functions()
        .filter_map(|(_, function)| function.debug_name.as_deref())
        .chain(
            module
                .live_continuations()
                .filter_map(|(_, continuation)| continuation.debug_name.as_deref()),
        )
        .any(|debug| debug == name)
}

/// A walk that applies what it is handed, its answer bound by a `let` nothing reads, through a field of a record and through a parameter. Each is called from one place and becomes a loop there.
const WALKS: &str = r#"
    use /std/{Nat, List, Proc, Fmt}
    pub struct Ops: pub Type {
        f: (Nat) -> Nat,
    }
    def through_field(ops: Ops, l: List(Nat)) -> Nat =>
        match l
        | [] => 0
        | [h, ..r] => match h | 0 => through_field(ops, r) | _ => ops.f(h) end
        end;
    def through_param(f: (Nat) -> Nat, l: List(Nat)) -> Nat =>
        match l
        | [] => 0
        | [h, ..r] => match h | 0 => through_param(f, r) | _ => f(h) end
        end;
    def dead_field(ops: Ops, l: List(Nat), n: Nat) -> Nat =>
        let a = through_field(ops, l);
        n + 1;
    def dead_param(f: (Nat) -> Nat, l: List(Nat), n: Nat) -> Nat =>
        let a = through_param(f, l);
        n + 2;
    def entry() -> /std/Io({}) =>
        let arguments = Proc/args()!;
        let n = List/length(arguments);
        let l = [n, 0, n + 1];
        let ops = Ops { f = (x) => x * 3 };
        Fmt/print("% %\n")(dead_field(ops, l, n))(dead_param((x) => x * 5, l, n));
    entry()
    "#;

/// A total walk whose answer nothing reads leaves no loop, whether what it applies is a field of what it is handed or a parameter: the loop carries its function's termination, and its body, once the applied function is known, observes nothing.
#[test]
fn a_total_walk_nothing_reads_leaves_no_loop() {
    let module = optimized(WALKS);
    for walk in ["/through_field", "/through_param"] {
        assert!(!holds(&module, walk), "{walk} stayed:\n{module}");
    }
}

/// A total walk its own step calls back leaves no loop where nothing reads its answer: the step, a function of a total definition, carries a termination of its own, so the walk that takes it in keeps the one it has.
#[test]
fn a_total_walk_its_own_step_calls_back_leaves_no_loop() {
    let [unread, read] = ["n", "a"].map(|answer| {
        optimized(&fill!(
            r#"
            use /std/{Nat, List, Proc, Fmt}
            pub struct Ops: pub Type {
                mix: (Nat) -> Nat,
                tag: Nat,
            }
            def walk(ops: Ops, n: Nat, acc: Nat) -> Nat =>
                match n
                | 0 => acc
                | k + 1 =>
                    let step(a: Nat) -> Nat => walk(ops, k, a);
                    step(ops.mix(acc))
                end;
            def walked(n: Nat) -> Nat =>
                let a = walk(Ops { mix = (x) => x + 1, tag = 0 }, n, 0);
                ${answer} + 1;
            def entry() -> /std/Io({}) =>
                let arguments = Proc/args()!;
                Fmt/print("%\n")(walked(List/length(arguments)));
            entry()
            "#,
            answer
        ))
    });
    assert!(!holds(&unread, "/walk"), "the walk stayed:\n{unread}");
    assert!(holds(&read, "/walk"), "the walk went:\n{read}");
}

/// A total walk handed a partial function stays, its answer unread, where the function's loop enters a total one each round and resumes at its exit: `g` is contified into the walk's loop and `h`'s into `g`'s, so `g`'s cycle passes through `h`'s marked loop, and closes by `g`'s own back edge, which no termination covers. Run, the program never ends.
#[test]
fn a_total_walk_whose_partial_step_cycles_through_a_total_loop_stays() {
    let module = optimized(
        r#"
        use /std/{Nat, Proc, List}
        def folded(k: (Nat) -> Nat, m: Nat, acc: Nat) -> Nat => match m | 0 => acc | p + 1 => folded(k, p, k(acc)) end;
        def f(k: (Nat) -> Nat, n: Nat) -> Nat =>
            folded(k, n, 1);
        def h(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => h(k) + 1 end;
        def g(n: Nat) -> Nat => match h(n) == 0 | true => 0 | false => g(n + 1) end;
        def entry() -> /std/Io({}) =>
            let arguments = Proc/args()!;
            let _ = f(g, List/length(arguments) + 3);
            /std/print("done");
        entry()
        "#,
    );
    assert!(holds(&module, "/g"), "{module}");
}

/// A walk no checker proves terminating stays, its answer unread: the loop carries no termination to drop it by.
#[test]
fn a_walk_not_shown_to_end_stays() {
    let module = optimized(
        r#"
        use /std/{Nat, List, Proc}
        def settle(n: Nat) -> Nat => match n | 0 => 0 | 1 => 1 | _ => settle(match n % 2 | 0 => n / 2 | _ => 3 * n + 1 end) end;
        def entry() -> /std/Io({}) =>
            let arguments = Proc/args()!;
            let a = settle(List/length(arguments) + 7);
            /std/print("done");
        entry()
        "#,
    );
    assert!(holds(&module, "/settle"), "{module}");
}

/// A walk down a tree by the function the tree holds stays, its answer unread, though it is shown to end: a loop may have built the function, as `mk` does, and the walk of what it built never returns. The control builds the tree and walks nothing.
#[test]
fn a_walk_down_a_function_read_out_of_a_value_stays() {
    let [walked, built] = [
        "walk(mk(List/length(arguments)))",
        "mk(List/length(arguments))",
    ]
    .map(|unread| {
        optimized(&fill!(
            r#"
            use /std/{Nat, Proc, List}
            induct W: Type | node((Nat) -> W) | leaf() end
            def walk(w: W) -> Nat => match w | node(f) => walk(f(0)) + 1 | leaf() => 0 end;
            def mk(n: Nat) -> W => W/node((k) => mk(k));
            def entry() -> /std/Io({}) =>
                let arguments = Proc/args()!;
                let _ = ${unread};
                /std/print("done");
            entry()
            "#,
            unread
        ))
    });
    // The walk's loop is a continuation of its caller's, named for the one parameter it takes.
    assert!(holds(&walked, "/walk@w"), "{walked}");
    assert!(!holds(&built, "/walk@w"), "{built}");
}

/// A walk that goes round through the data stays, its answer unread, though it is shown to end and a guard may end it: the function a value holds is a declaration of its own, which hands back a value that holds it again. It is so of a walk of the value and of one of the function. Each control's declaration hands back a value that holds none, and nothing of the walk is left.
#[test]
fn a_walk_round_a_function_a_declaration_hands_back_stays() {
    for (walked, held, ended, walk) in [
        (
            "induct W: Type | node((Nat) -> W) | leaf() end
            def walk(w: W, n: Nat) -> Nat => match w | leaf() => 0 | node(f) => match n == 1000 | true => 1 | false => walk(f(0), n) end end;
            def again(k: Nat) -> W => ${answered};",
            "W/node(again)",
            "W/leaf()",
            "walk(again(0), List/length(arguments))",
        ),
        (
            "induct Step: Type | done() | more((Nat) -> Step) end
            def walk(f: (Nat) -> Step, n: Nat) -> Nat => match f(0) | done() => 0 | more(g) => match n == 1000 | true => 1 | false => walk(g, n) end end;
            def again(k: Nat) -> Step => ${answered};",
            "Step/more(again)",
            "Step/done()",
            "walk(again, List/length(arguments))",
        ),
    ] {
        let [round, control] = [held, ended].map(|answered| {
            let declared = walked.replace("${answered}", answered);

            optimized(&fill!(
                r#"
            use /std/{Nat, Proc, List}
            ${declared}
            def entry() -> /std/Io({}) =>
                let arguments = Proc/args()!;
                let _ = ${walk};
                /std/print("done");
            entry()
            "#,
                declared,
                walk
            ))
        });
        assert!(holds(&round, "/walk"), "{round}");
        assert!(!holds(&control, "/walk"), "{control}");
    }
}
