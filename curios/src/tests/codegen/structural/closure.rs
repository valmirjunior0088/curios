//! The closure ABI: table indices, interned capture-free closures, the escaping uses that coexist with direct ones, and the convoys that need none.

use crate::test_support::*;

// -- general corpus ---------------------------------------------------------

/// A genuinely unknown higher-order call retains the closure ABI and dispatches through its arity's typed table. `f` is selected at runtime, so it cannot be devirtualized: the module declares `$clsr/…` closure types, materializes the branches as environments carrying their body's `i32` table index, and dispatches through `call_indirect`.
#[test]
fn unknown_higher_order_call_uses_closure_abi_and_call_indirect() {
    let wat = wat(HIGHER_ORDER);
    assert!(
        wat.contains("call_indirect $clsr/"),
        "the unknown call dispatches through its arity's closure table"
    );
    assert!(wat.contains("$clsr/"), "the closure ABI is retained");
}

/// The closure ABI's code field is an `i32` table index, and nothing in *function code* touches a funcref. Construction writes `i32.const`, dispatch reads the field into `call_indirect`, and one typed table per arity — `(ref null $clsr/N)`, filled by an active element segment at offset 1, slot 0 null so a zeroed code field traps — carries that arity's bodies. The element type is what satisfies the `call_indirect` signature check statically, so the per-dispatch runtime subtype check has no site left to fire on; the only `ref.func`s in a module are the segments' items, and `call_ref` is absent everywhere.
#[test]
fn closures_carry_their_code_as_a_table_index() {
    for (label, source) in [
        ("lcg", LCG),
        ("trees", TREES),
        ("higher-order", HIGHER_ORDER),
        ("direct/escaping", DIRECT_ESCAPING),
        ("function-only", FUNCTION_ONLY),
        ("mutual-recursion", MUTUAL_RECURSION),
        ("split-return", SPLIT_RETURN),
        ("uncurry", UNCURRY),
        ("string-walk", STRING_WALK),
        ("looped-pick", LOOPED_PICK),
    ] {
        let wat = wat(source);
        assert_eq!(
            wat.matches("ref.func").count(),
            wat.matches("(item ref.func").count(),
            "{label}: every funcref materialization is an element-segment item",
        );
        assert!(
            !wat.contains("call_ref"),
            "{label}: no dispatch reads a funcref back",
        );
    }

    let wat = wat(HIGHER_ORDER);
    assert!(
        wat.contains("(field $! i32)"),
        "the environment's code field is an ordinary i32",
    );
    assert!(
        wat.contains("(table $clsr/") && wat.contains("(ref null $clsr/"),
        "each arity's typed table holds its closure bodies",
    );
    assert!(
        wat.contains("(offset i32.const 1) (ref $clsr/"),
        "an active typed segment fills each table from slot 1, leaving slot 0 null",
    );
}

/// A capture-free closure constructed in a loop pins as a module const: the constant hoister interns it like any constant aggregate, its code field being an `i32` rather than a `ref.func` the start function would have to build — so the loop's arms reference globals and no per-iteration environment construction survives in function code. The environments are built exactly once, in `$start`.
#[test]
fn a_capture_free_closure_in_a_loop_interns_as_a_const() {
    let wat = wat(LOOPED_PICK);

    // `spin` owns the 40009 modulus and is contified into the entry, so the claim is made of the loop itself; the two lambdas own 30011 and are lifted to their own functions.
    for hot_loop in loops_containing(&wat, "40009") {
        assert!(
            !hot_loop.contains("struct.new $envr/"),
            "the loop constructs no environment per iteration: {hot_loop}",
        );
        assert!(
            hot_loop.contains("global.get $const/"),
            "the arms reference the interned consts instead: {hot_loop}",
        );
    }

    let functions = functions(&wat);
    let start = functions
        .iter()
        .find(|function| function.name == "$start")
        .expect("the module has a start function");
    assert!(
        start.body.matches("struct.new $envr/").count() >= 2,
        "both lambdas materialize once, at instantiation: {}",
        start.body,
    );
}

/// Direct and escaping uses of the same function coexist. A function used both directly and as a first-class value is emitted once as `$func/<N>` (the direct callee) and once as `$clsr/<N>` (the escaping wrapper) under the same index, so the set of directly-called `$func/<N>` indices and the set of allocated `$envr/<N>` environments overlap — the environment carries its wrapper's index, and its allocation is what materializing the closure is.
#[test]
fn direct_and_escaping_uses_coexist() {
    let wat = wat(DIRECT_ESCAPING);
    let called_directly = indices(&wat, "call $func/");
    let escaped = indices(&wat, "struct.new $envr/");

    assert!(
        called_directly.intersection(&escaped).next().is_some(),
        "some function must be both directly called and materialized as a closure\n\
         direct: {called_directly:?}  escaping: {escaped:?}",
    );
}

/// A returned closure the caller also captures keeps being a closure: absorbing the application would hand the capturing lambda the applied answer in the closure's place, and this program would trap inside the lambda with no argument and inside `mk` with three. The admission walk enters the lambda to see it.
#[test]
fn a_returned_closure_the_caller_also_captures_is_not_absorbed() {
    let [raw, optimized] = compiled_both(UNCURRY_CAPTURED);
    for args in [&[][..], &["a", "b", "c"][..]] {
        assert_eq!(run_with(&raw, args), b"2 10", "raw, {args:?}");
        assert_eq!(run_with(&optimized, args), b"2 10", "optimized, {args:?}");
    }
}

/// A function one of whose arms returns through a call — a tail call through a closure — keeps returning a closure: absorbing the application would leave that arm handing back the closure its callers no longer apply, and this program would trap where `Parse`'s `chain` reads the `Result` the parser was meant to return, unoptimized as well as optimized.
#[test]
fn a_closure_one_arm_returns_through_a_call_is_not_absorbed() {
    let [raw, optimized] = compiled_both(UNCURRY_THROUGH_A_CALL);
    assert_eq!(run_with(&raw, &[]), b"+0.002579\n", "raw");
    assert_eq!(run_with(&optimized, &[]), b"+0.002579\n", "optimized");
}

/// A recursive performance whose answer is dropped compiles: the recursion's own call stands in the innermost tail of the nest its `Io` makes, so the application it resumes into is rewritten after that nest's collapse removed the level it returned to, and it jumps where the collapsed function returns.
#[test]
fn a_recursive_performance_whose_answer_is_dropped_compiles() {
    wat(r#"
        use /std/{Io, Nat}
        def spin(n: Nat) -> Io({}) => let m = Io/pure(n + 1)!; spin(m);
        def entry() -> Io({}) => let _ = spin(0)!; /std/print("done");
        entry()
        "#);
}

/// A returned closure that every caller applies is absorbed into the callee, so nothing allocates it and nothing calls through it.
///
/// All three are asserted because each alone is satisfiable the wrong way. A module that allocated nothing but still dispatched indirectly would have moved the cost rather than removed it; one that dispatched directly while still allocating would pay for a closure nothing reaches; and both hold vacuously of a module where the recursion was simply peeled away, which is what a fixture inside the inline budget produces.
///
/// The `call_indirect` exemption is `main`'s and the `$io/` thunks', following [`trees_hot_arithmetic_has_no_indirect_calls`]: a program *is* a description, so forcing one is structurally an indirect call. It goes through [`user_functions_with`] rather than [`user_allocations`] because the instruction names the table and the closure *type* it calls through and never the callee, leaving the enclosing function as the only thing that says whose call it is.
///
/// **The environment goes with the closure, and that is the emitter's doing rather than this transform's.** A free value reaches a directly-called function as a lifted parameter and an escaping one as an environment field — one decision, taken in `machine::build` — so absorbing the application moves `walk`'s captured `n` from the second case to the first for free. The emitted pair takes it as a parameter and allocates nothing.
#[test]
fn a_returned_closure_every_caller_applies_is_absorbed() {
    let wat = wat(UNCURRY);
    let functions = functions(&wat);

    let closures = user_allocations(&wat, "struct.new $clsr/");
    assert!(
        closures.is_empty(),
        "an absorbed closure is never built: {closures:?}"
    );

    let indirect = user_functions_with(&functions, "call_indirect");
    assert!(
        indirect.is_empty(),
        "nor does the application it received stay indirect: {indirect:?}"
    );

    // Located by the walk's own arithmetic, since no surviving name is load-bearing: the absorbed step becomes a parameter of the function that used to return it, and a loop of that function where it defines the step, so the walk is identified by what it computes.
    let stepping = functions
        .iter()
        .filter(|function| function.body.contains("30011"))
        .collect::<Vec<_>>();
    assert!(!stepping.is_empty(), "the walk survives");
    for function in stepping {
        assert!(
            function.body.contains("loop $") || function.body.contains("return_call $func/"),
            "as a loop, or handing on directly in tail position, rather than being peeled: {}",
            function.name,
        );
    }
}

/// A convoy — a match applied to the evidence its arms take, spelled `end(evidence)` — erases to arms that each bind a function of nothing and jump it to a join that only calls it. Called where it is known, each arm's function has one direct caller and inlines, so a loop running a convoy per step allocates no environment and calls nothing indirectly.
#[test]
fn a_convoy_in_a_hot_loop_allocates_no_closure() {
    const CONVOY: &str = r#"
        use /std/{Nat, Bool, Eq, List, Proc}
        def step(x: Nat) -> Nat =>
            match x % 2 == 0
            | true => (_: Eq()(x, x)) => x / 2
            | false => (_: Eq()(x, x)) => 3 * x + 1
            end(Eq/refl());
        def loop(k: Nat, x: Nat) -> Nat =>
            match k | 0 => x | kp + 1 => loop(kp, step(x) % 65537) end;
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            /std/print(Nat/to_str(loop(taint, 7)));
        entry()
        "#;

    let wat = wat(CONVOY);
    for hot_loop in loops_containing(&wat, "65537") {
        assert!(
            !hot_loop.contains("struct.new $envr/"),
            "no arm's environment is allocated in the loop"
        );
        assert!(
            !hot_loop.contains("struct.new $clsr/"),
            "no closure is allocated in the loop"
        );
        assert!(
            !hot_loop.contains("call_indirect"),
            "no arm is called indirectly in the loop"
        );
    }
}

/// A closure every flow into a position hands of one arity is declared at that arity's environment type, so a loop calling it reads its code with no cast: a cast to the arity's environment, the supertype of every closure's of it and so no final type, is the engine's subtype walk on every call. The loop is handed one of two closures the program chooses as it runs, since one it is always handed is a function its body calls directly.
#[test]
fn a_closure_of_one_arity_reaches_its_call_with_nothing_to_cast() {
    const REPEAT: &str = r#"
        use /std/{Nat, List, Proc}
        def repeat(k: Nat, f: (Nat) -> Nat, x: Nat) -> Nat =>
            match k | 0 => x | kp + 1 => repeat(kp, f, f(x) % 65537) end;
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            let step: (Nat) -> Nat =
                match taint % 2 | 0 => (y) => y * 3 + taint | _ => (y) => y * 5 + taint end;
            /std/print(Nat/to_str(repeat(taint, step, 7)));
        entry()
        "#;

    let wat = wat(REPEAT);
    for hot_loop in loops_containing(&wat, "65537") {
        assert!(
            hot_loop.contains("call_indirect $clsr/1"),
            "the loop calls the closure it was handed"
        );
        assert!(
            !hot_loop.contains("ref.cast (ref $envr/"),
            "and casts nothing to reach its code"
        );
    }
}

/// A recursion that answers a function, applied at every turn to an argument that turn computes, takes the argument as a parameter of its own and runs as a loop: the argument is computed ahead of the recursive call, so nothing stands between what the call answers and its application.
#[test]
fn a_recursion_applied_to_an_argument_it_computes_builds_no_closure() {
    const DESCENT: &str = r#"
        use /std/{Nat, List, Proc, prove}
        def down(n: Nat, a: Nat) -> Nat =>
            Nat/descend(
                (x: Nat) => x,
                (_: Nat) => (Nat) -> Nat,
                (x, again) =>
                    match x
                    | 0 => (a) => a
                    | k + 1 => (a) => again(k, prove())((a * 31 + k) % 65537)
                    end,
                n)(
                a);
        def entry() -> /std/Io({}) =>
            let taint = List/length(Proc/args()!);
            /std/print(Nat/to_str(down(taint, 7)));
        entry()
        "#;

    let wat = wat(DESCENT);
    let closures = user_allocations(&wat, "struct.new $clsr/");
    assert!(
        closures.is_empty(),
        "the function each turn answers is never built: {closures:?}"
    );
    for hot_loop in loops_containing(&wat, "65537") {
        assert!(
            !hot_loop.contains("call_indirect"),
            "and none is called through: {hot_loop}"
        );
    }
}
