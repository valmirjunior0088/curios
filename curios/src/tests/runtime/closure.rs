//! Closures and local recursion surviving erasure and codegen, including the shapes a knot builds.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_module::RootSource,
    curios_native::test_support::*,
    curios_pipeline::{Judging, Stage, compile_with_prelude},
    curios_surface::Entrypoint,
};

#[test]
fn nullary_closure_survives_erasure_and_codegen() {
    // A nullary closure stored in an inductive field and called indirectly through `call_indirect` — the erasure and codegen path that needs `clsr_arities`. Zero-arity closures survive it, which is what lets the suspension/continuation thunks drop their dummy unit argument (`() -> T` rather than `({}) -> T`). The suspension carries a *description* rather than performing on the way through: `force` walks the `later` closure to the `now` payload, and the write happens where that payload is forced, so the output still proves the closure was reached and called. `force` does not descend, so it is handed a value of what it answers.
    assert_eq!(
        run(r#"
        use /std/{Str, Io}
        induct Susp(A : Type) : Type
        | now(A)
        | later(() -> Susp(A))
        end
        let force(@A : Type, s : Susp(A), otherwise : A) -> A =>
            match s
            | now(a) => a
            | later(k) => force(k(), otherwise)
            end;
        let prog : Susp(/std/Io({})) =
            Susp/later(() => Susp/now(/std/print("ok")));
        let entry() -> /std/Io({}) =>
            let r = force(prog, /std/Io/pure(()));
            let _ = r!;
            let _ = /std/print("!")!;
            /std/Io/pure(());
        entry()
        "#),
        b"ok!"
    );
}

#[test]
fn end_to_end() {
    let source = r#"
        induct Pair : Type
        | left(std/Int)
        | right(std/Flt)
        end
        let pair : Pair = Pair/left(+42);
        let score : (_ : Pair) -> std/Int = (p) =>
            match p
            | left(_) => +42
            | right(_) => +7
            end;
        let entry() -> /std/Io({}) =>
            let _ = /std/print(std/Int/to_str(score(pair)))!;
            /std/Io/pure(());
        entry()
        "#;

    assert_eq!(run(source), b"+42");
}

// Local binders shadow like-named *module* bindings, and a local name never leaks past its lexical scope. Inside `mod Foo` the module binding is `Foo/go`: an inner `let go` must shadow it (so `shadowed` is 3, not the captured 7), while a `go` that is a sibling of an inner `let go = 3` — reached only after that scope closes — must resolve back to `Foo/go` (so `sibling` is 7, not a leaked, unbound bare `go`). Encoded as 3*10 + 7 = 37, so the unlawful-capture regression reads 77 and a scope leak fails to compile.
#[test]
fn local_binders_shadow_module_bindings_without_leaking() {
    let source = r#"
        use /std/{Nat, Str, Io}
        mod Foo {
            pub let go : /std/Nat = 7;
            pub let shadowed : /std/Nat =
                let go : /std/Nat = 3;
                go;
            pub let sibling : /std/Nat =
                let probe : /std/Nat = (() => let go : /std/Nat = 3; go)();
                go;
        }
        let entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(Nat/add(Nat/mul(Foo/shadowed, 10), Foo/sibling)))!;
            /std/Io/pure(());
        entry()
        "#;

    assert_eq!(run(source), b"37");
}

// Named fields end to end: a dependent record (the vector's length indexes its type) constructed with written names, consumed through `.label` and `.index` access on the same value — both resolve to the same positional projection.
#[test]
fn triangular_sum() {
    let source = r#"
        let triangle(n : std/Nat) -> std/Nat =>
            match n
            | 0 => 0
            | pred + 1 => std/Nat/add(triangle(pred), pred)
            end;
        let result : std/Nat = triangle(5);
        let entry() -> /std/Io({}) =>
            let _ = /std/print(std/Nat/to_str(result))!;
            /std/Io/pure(());
        entry()
        "#;

    assert_eq!(run(source), b"10");
}

#[test]
fn multi_arg_function() {
    let source = r#"
        let add : (std/Int, std/Int) -> std/Int = (x, y) => std/Int/add(x, y);
        let entry() -> /std/Io({}) =>
            let _ = /std/print(std/Int/to_str(add(+3, +4)))!;
            /std/Io/pure(());
        entry()
        "#;

    assert_eq!(run(source), b"+7");
}

#[test]
fn curried_function() {
    let source = r#"
        let add : (std/Int) -> (std/Int) -> std/Int = (x) => (y) => std/Int/add(x, y);
        let entry() -> /std/Io({}) =>
            let _ = /std/print(std/Int/to_str(add(+3)(+4)))!;
            /std/Io/pure(());
        entry()
        "#;

    assert_eq!(run(source), b"+7");
}

#[test]
fn folds_constant_arg_through_let_function() {
    // `let f(x) = Nat/add(x, 1); f(3)` must fold end-to-end to a literal `4`. The observation point is the host call that consumes it rather than main's return continuation: a program's tail is a description yielding unit, so no user value reaches that continuation at all. `proc_exit` is the shortest host operation, reached here through the narrowing to its `Byte` that the literal discharges, and the code is its first operand, the lane's following it, so a surviving `NatAdd` would mean the fold did not happen.
    let source = r#"
        use /std/{Nat, Byte}
        let f(x : Nat) -> Nat => Nat/add(x, 1);
        /std/Proc/exit(Byte/of_nat(f(3)))
        "#;

    let entrypoint = source.parse::<Entrypoint>().unwrap();

    let mut optimized = None;
    compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| {
            if let Stage::CpsOptm(module) = stage {
                optimized = Some(module.clone());
            }
        },
    )
    .expect("compile succeeded");

    let optimized = optimized.expect("Stage::CpsOptm observed");
    assert!(
        !emits(&optimized, |op| *op == curios_cps::Intrinsic::NatAdd),
        "the addition must fold at compile time, got:\n{optimized}",
    );
    assert!(
        optimized.nodes().iter().flatten().any(|node| matches!(
            node,
            curios_cps::Node::Foreign { function, args, .. }
                if function.name() == curios_abi::HostOp::ProcExit.declared()
                    && matches!(
                        args.as_slice(),
                        [curios_cps::Atom::Literal(curios_cps::Literal::Nat(folded)), ..]
                            if u32::try_from(folded).ok() == Some(4)
                    )
        )),
        "expected the folded 4 to reach the exit, got:\n{optimized}",
    );
}

// A local `rec` nested inside another local `rec`'s body: `go` (inner) is an ordinary term-level construct here — never lambda-lifted, never spliced anywhere — so it just works, elaborated and erased in place exactly where written. Runtime-tainted so codegen cannot const-fold it away.
#[test]
fn nested_local_rec_runs_correctly() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Str, List, Io}
        let f(n : Nat) -> Nat =>
            (() => let go(i : Nat) -> Nat =>
                match i
                | 0 => 0
                | k + 1 => go(k) + 1
                end;
             go(n))();
        let entry() -> /std/Io({}) =>
            /std/print(Nat/to_str(f(List/length(/std/Proc/args()!) + 4)));
        entry()
        "#),
        b"4"
    );
}

// A local `rec` nested inside a top-level `rec` member, calling that enclosing member by name: since nothing gets lambda-lifted or spliced as a separate item, there is no forward-reference to worry about — `go` just resolves `f` through ordinary lexical/context scoping, exactly where it's written.
#[test]
fn local_rec_calls_enclosing_rec_member() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Str, List, Io}
        let f(n : Nat) -> Nat =>
            (() => let go(i : Nat) -> Nat =>
                match i
                | 0 => 0
                | k + 1 => f(k) + go(k)
                end;
             go(n))();
        let entry() -> /std/Io({}) =>
            /std/print(Nat/to_str(f(List/length(/std/Proc/args()!) + 3)));
        entry()
        "#),
        b"0"
    );
}

/// A value that names itself under a lambda and that nothing reads is admitted, and the program beside it runs: only a value that reads itself as it is initialized is refused, read or not.
#[test]
fn an_unread_value_naming_itself_under_a_lambda_is_admitted() {
    assert_eq!(
        run(r#"
        use /std/{Nat, List, Io, Proc, print}
        induct Stream : pub Type | cons(head: Nat, tail: () -> Stream) | ended() end
        let make(n: Nat) -> Nat =>
            let ones: Stream = Stream/cons(1, () => ones);
            n;
        let main() -> Io({}) => print(Nat/to_str(make(List/length(Proc/args()!) + 5)));
        main()
        "#),
        b"5"
    );
}

// A sibling signature may demand the result shape of a recursive type family while the group is still being checked. Protected slots prevent conversion from solving the knot, but shape-demanding reduction can still unfold a filled slot productively: `val : T(2)` reaches `Nat`. Indexed inductive families lower to this same shape, so the prelude depends on the distinction.
#[test]
fn recursive_group_signature_reduces_concrete_type_family() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Str, List, Io}
        let entry() -> /std/Io({}) =>
            let taint = List/length(/std/Proc/args()!) + 3;
            let T(n : Nat) -> Type =>
                match n
                | 0 => Nat
                | k + 1 => T(k)
                end
            and val : T(2) =
                taint;
            /std/print(Nat/to_str(val));
        entry()
        "#),
        b"3"
    );
}

// A padded nullary constructor beside a closure-carrying one, through a join the optimizer split into fields, with nothing the compile-time evaluator can fold. The two constructors share a row whose closure slot `nothing` leaves padded; the continuation split carries that padding as a filler, and the join's head rebuilds the row from its field parameters through the slot's cast, which the null a filler travels as passes where a boxed zero would fail. The tags depend on the process arguments so the fold runs at run time, which is the only place the trap was.
//
// The family here is written for the shape rather than borrowed from a library, so no redesign of a library type can retire the fixture by making its vehicle flat.
#[test]
fn a_padded_variant_survives_a_split_join_at_run_time() {
    let (system, io) = MockHost::builder().args(["program", "argument"]).build();
    run_text(
        r#"
        use /std/{Nat, Bool, Str, List, Proc, Io}

        induct Thing(E: Type): pub Type
        | nothing()
        | stop()
        | doing(Io(E))
        | many(List(Thing(E)))
        end

        let flatten(@E: Type, c: Thing(E)) -> {quit: Bool, pending: List(Io(E))} =>
            match c
            | nothing() => (quit = false, pending = [])
            | stop() => (quit = true, pending = [])
            | doing(a) => (quit = false, pending = [a])
            | many(cs) =>
                List/fold(
                    cs,
                    (quit = false, pending = []),
                    (inner, acc) =>
                        let f = flatten(inner);
                        (quit = acc.quit || f.quit, pending = [..acc.pending, ..f.pending]))
            end;

        let step(model: Nat, tag: Nat) -> {Nat, Thing(Nat)} =>
            match
            | tag == 1 => (model + 1, Thing/nothing())
            | tag == 2 => (model, Thing/stop())
            | tag == 3 => (model, Thing/doing(Io/pure(model * 2)))
            | _ => (model, Thing/nothing())
            end;

        let drive(start: Nat, tags: List(Nat)) -> {model: Nat, quit: Bool, pending: List(Io(Nat))} =>
            List/fold(
                tags,
                (model = start, quit = false, pending = []),
                (t, acc) =>
                    match acc.quit
                    | true => acc
                    | false =>
                        let next = step(acc.model, t);
                        let f = flatten(next.1);
                        (model = next.0, quit = f.quit, pending = [..acc.pending, ..f.pending])
                    end);

        let entry() -> /std/Io({}) =>
            let n = List/length(Proc/args()!);
            let d = drive(n + 6, [1, 3]);
            /std/print(Str/flatten([Nat/to_str(d.model), ":", Nat/to_str(List/length(d.pending))]));
        entry()
        "#,
        system,
    )
    .expect("expected result");
    assert_eq!(io.output(), b"8:1");
}

/// A closure whose arity a run-time value decides is called at each. A function type computed from a `Bool` leaves one application for each shape, and a copy the optimizer specializes to one arm keeps the other arm's application, which no run arrives at (`curios-cps`'s `Module::applies`). Both arities are asked in one run, over a value only the host knows.
#[test]
fn a_closure_whose_arity_a_value_decides_is_called_at_each() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Bool, Str, List}
        let Shape(b : Bool) -> Type =>
            match b | true => (Nat) -> Nat | false => (Nat, Nat) -> Nat end;
        let pick(b : Bool) -> Shape(b) =>
            match b | true => (x) => x + 1 | false => (x, y) => x + y end;
        let apply(b : Bool, f : Shape(b)) -> Nat =>
            match b
            | true => f(10)
            | false => f(10, 20)
            end;
        let entry() -> /std/Io({}) =>
            let args = /std/Proc/args()!;
            let b = List/length(args) == 0;
            /std/print(
                Str/flatten(
                    [
                        Nat/to_str(apply(b, pick(b))),
                        " ",
                        Nat/to_str(apply(Bool/not(b), pick(Bool/not(b))))]));
        entry()
        "#),
        b"11 30".to_vec()
    );
}

/// A value whose type an arm decides is read, in the arm no run takes, as what it is not: applied to two arguments where it takes one, or where it is a number or a bare payload, or taken apart as another structure, a tuple or a family. The copy evaluation makes of a closure puts the value in its place there, an arm's own equations put it there with no copy, an alias hides it until explication, and a flag read out of a box leaves the arm no pass can fold; each program answers from the arm it takes.
#[test]
fn a_value_read_as_another_kind_where_no_run_arrives_is_never_read() {
    let arities = "let Shape(b: Bool) -> Type => match b | true => (Nat) -> Nat | false => (Nat, Nat) -> Nat end;";
    let numbers =
        "let Shape(b: Bool) -> Type => match b | true => Nat | false => (Nat) -> Nat end;";
    let payloads = "induct Kept: Type | kept(n: Nat) | lost() end
        let Shape(b: Bool) -> Type => match b | true => Kept | false => (Nat) -> Nat end;
        let held(k: Kept) -> Nat => match k | kept(n) => n | lost() => 0 end;";
    let records = |other: &str| {
        fill!(
            "struct Two: Type { a: Nat, b: Nat }
        struct Three: Type { a: Nat, b: Nat, c: Nat }
        induct Pick: Type | left(Nat, Nat) | right(Nat) end
        induct Hue: Type | red() | green() | blue() end
        let Shape(b: Bool) -> Type => match b | true => Two | false => ${other} end;",
            other
        )
    };
    let (three, triple, pick, hue) = (
        records("Three"),
        records("{Nat, Nat, Nat}"),
        records("Pick"),
        records("Hue"),
    );
    let two = "Two { a = x, b = x + 1 }";
    let wrapped = "let wrap(b: Bool, f: Shape(b)) -> (Nat) -> Nat => (k) => match b | true => f(k) | false => f(k, k) end;";
    let equated = |bound: &str, taken: &str, other: &str| {
        fill!(
            "let same(@A: Type, a: A) -> A => a;
        let f(k: (Nat) -> Bool, x: Nat, y: Nat, p: Eq()(x, y)) -> Nat =>
            match k(x)
            | false => 0
            | true =>
                let g: Shape(k(x)) = ${bound};
                match k(y) | true => ${taken} | false => let refl() = p; ${other} end
            end;
        let asked(n: Nat) -> Nat => f((_) => true, n, n, Eq/refl());",
            bound,
            taken,
            other
        )
    };
    let run_time =
        "let main() -> Io({}) => let n = List/length(Proc/args()!); print(Nat/to_str(asked(n)));
        main()";
    // The flag comes out of a box, so nothing knows it before the program runs.
    let boxed = "let main() -> Io({}) =>
            let n = List/length(Proc/args()!);
            let few: (Nat) -> Bool = (m) => m < 7;
            let more: (Nat) -> Bool = (m) => m < 9;
            let b = Box/new(match n | 0 => few | _ => more end)!;
            let k = Box/get(b)!;
            print(Nat/to_str(f(k, n, n, Eq/refl())));
        main()";

    for (declared, program, tail, answer) in [
        (
            arities,
            fill!("${wrapped}
        let w: (Nat) -> Nat = wrap(true, (a) => a + 1);", wrapped),
            "print(Nat/to_str(w(2)))",
            "3",
        ),
        (
            arities,
            fill!("${wrapped}
        let asked(x: Nat) -> Nat => wrap(true, (a) => a + 1)(x);", wrapped),
            run_time,
            "1",
        ),
        (
            numbers,
            "let wrap(b: Bool, f: Shape(b)) -> (Nat) -> Nat => (k) => match b | true => f + k | false => f(k) end;
        let w: (Nat) -> Nat = wrap(true, 1);".to_string(),
            "print(Nat/to_str(w(2)))",
            "3",
        ),
        (arities, equated("(a) => a + 1", "g(1)", "g(1, 2)"), run_time, "2"),
        (arities, equated("(a) => a + 1", "g(1)", "g(1, 2)"), boxed, "2"),
        (
            arities,
            equated("same(@(Nat) -> Nat, (a) => a + 1)", "g(1)", "g(1, 2)"),
            run_time,
            "2",
        ),
        (
            payloads,
            "let wrap(b: Bool, f: Shape(b)) -> (Nat) -> Nat => (k) => match b | true => held(f) + k | false => f(k) end;
        let asked(x: Nat) -> Nat => wrap(true, Kept/kept(5))(x);".to_string(),
            run_time,
            "5",
        ),
        (payloads, equated("Kept/kept(5)", "held(g)", "g(1)"), run_time, "5"),
        (three.as_str(), equated(two, "g.b", "g.c"), run_time, "1"),
        (triple.as_str(), equated(two, "g.b", "g.2"), run_time, "1"),
        (triple.as_str(), equated(two, "g.b", "g.2"), boxed, "1"),
        (
            pick.as_str(),
            equated(two, "g.b", "match g | left(m, n) => m + n | right(m) => m end"),
            run_time,
            "1",
        ),
        (
            hue.as_str(),
            equated(two, "g.b", "match g | red() => 0 | green() => 1 | blue() => 2 end"),
            run_time,
            "1",
        ),
    ] {
        let source = fill!(
            "use /std/{Nat, Bool, Box, Eq, List, Io, Proc, print}
        ${declared}
        ${program}
        ${tail}",
            declared,
            program,
            tail
        );

        assert_eq!(run(&source), answer.as_bytes(), "{source}");
    }
}
