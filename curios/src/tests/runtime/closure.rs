//! Closures and local recursion surviving erasure and codegen, including the shapes a knot builds.

use {
    crate::test_support::*,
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

// A non-capturing, self-referential value `rec` (`loop : Nat = loop`) that the program never calls: under lambda-lifting its self-aliased value slot would be dropped by the optimizer's copy-propagation, so it stays a term-level `Rec`, erased in place, and its mere existence has no effect on the rest of the program.
#[test]
fn self_referential_value_rec_never_forced_compiles_and_runs() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Str, List, Io}
        let make(n : Nat) -> Nat =>
            let loop : Nat = loop;
            n;
        let entry() -> /std/Io({}) =>
            /std/print(Nat/to_str(make(List/length(/std/Proc/args()!) + 5)));
        entry()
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
