//! What survives to codegen once a `/std/Fmt` format string is a literal: the residual after partial evaluation, and the absence of any formatter in the emitted CPS. What a `%` slot shows is `/std/Fmt`'s own tests'.
//!
//! The rendering half is the witness each slot dispatches through. The specialization half is that a literal format string parses at compile time — the ANF `evaluate` pass folds the parse to a constant spine and `specialize` unrolls the fold over it, so neither the parser nor the generic fold reaches the backend.

use {
    crate::test_support::*,
    curios_native::{ForeignBindings, test_support::*},
    curios_pipeline::{Judging, Stage, compile_with_prelude},
    curios_surface::{Entrypoint, RootSource},
};

/// Whether the printed ANF still holds any of `/std/Parse`'s *code*. The printer lists every registered schema whether or not anything uses it, so `/std/Parse/Error`'s product line is not evidence the parser web survived; a function, value or group named under `/std/Parse/` is.
fn names_parse_code(anf: &str) -> bool {
    anf.lines()
        .filter(|line| line.contains("/std/Parse/"))
        .any(|line| !line.starts_with("family ") && !line.starts_with("product "))
}

#[test]
fn print_partial_evaluation_reduces_residual() {
    // End-to-end residue guard for the staging stack on `Fmt/print("% is %")(name)(30)` with a *runtime* first argument. The ANF `evaluate` pass folds the closed prefix — the format-string parse (Parse combinators and the segment UTF-8 revalidation included) runs at compile time and `Fmt/print(lit)` reifies as the curried hole-filling closure over a constant `Fmt` spine. What stays runtime is exactly the runtime work: specialized `go_with` over the spine, the runtime `Str` slot (`Str/trim` and stdin UTF-8 validation through `classify`, shown by `Show(Str)` identity), and the `Nat` slot (`Show(Nat)` = `Nat/to_str`'s digit producer). The single-entry `go_with` spine is then contified into the entry, so the boundary is pinned by the surviving `Nat/to_str` digit producer together with the absence of the generic `Fmt/print` driver and the compile-time `Parse` combinators.
    let source = r#"
        use /std/{Str, Bytes, Fmt, Io, Proc}

        def entry() -> /std/Io({}) =>
            match Io/Try/run(Io/read(Proc/stdin, 1024))!
            | success(bytes(bytes, @_)) =>
                match Str/try_of_bytes(bytes)
                | success(s) => Fmt/print("% is %")(Str/trim(s))(30)
                | failure(_) => /std/print("invalid input")
                end
            | success(ended()) => /std/print("invalid input")
            | failure(_) => /std/print("invalid input")
            end;
        entry()
        "#;

    let entrypoint = source
        .parse::<Entrypoint>()
        .expect("failed to parse source");

    let mut cps_optm = None;

    let (wasm_module, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| {
            if let Stage::CpsOptm(module) = stage {
                cps_optm = Some(format!("{module}"));
            }
        },
    )
    .expect("compile succeeded");

    let cps = cps_optm.expect("Stage::CpsOptm observed");
    assert!(
        cps.contains("/std/Nat/to_str")
            && !cps.contains("/std/Fmt/print")
            && !cps.contains("/std/Parse/"),
        "expected only the specialized formatting spine after staging, got:\n{cps}",
    );

    let (system, io) = MockHost::builder().stdin_lines(["Alice"]).build();
    run_wasm(&wasm_module, foreigns, system, ForeignBindings::empty())
        .expect("execution succeeded");
    assert_eq!(io.output(), b"Alice is 30");
}

#[test]
fn print_runtime_args_specializes_spine() {
    // The mixed case: a literal format string with runtime hole arguments. The ANF `evaluate` pass folds the parse to a constant `Fmt` spine, and `specialize` unrolls `go_with` over it — the anf-optm module carries the minted spine items and neither the format-string parser nor the generic fold survives to codegen.
    let source = r#"
        use /std/{Str, Bytes, Fmt, Io, Proc}

        def entry() -> /std/Io({}) =>
            match Io/Try/run(Io/read(Proc/stdin, 1024))!
            | success(bytes(bytes, @_)) =>
                match Str/try_of_bytes(bytes)
                | success(s) => Fmt/print("% is %")(Str/trim(s))(30)
                | failure(_) => /std/print("invalid input")
                end
            | success(ended()) => /std/print("invalid input")
            | failure(_) => /std/print("invalid input")
            end;
        entry()
        "#;

    let entrypoint = source
        .parse::<Entrypoint>()
        .expect("failed to parse source");

    let mut anf_optm = None;

    let (wasm_module, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| {
            if let Stage::AnfOptm(module) = stage {
                anf_optm = Some(format!("{module}"));
            }
        },
    )
    .expect("compile succeeded");

    let anf = anf_optm.expect("Stage::AnfOptm observed");
    assert!(
        anf.contains("$/std/Fmt/go_with("),
        "expected the spine-specialized fold called, got:\n{anf}",
    );
    assert!(
        !anf.contains("parse_fmt") && !names_parse_code(&anf) && !anf.contains("rec ~"),
        "expected the parser and the generic fold pruned, got:\n{anf}",
    );

    let (system, io) = MockHost::builder().stdin_lines(["Bob"]).build();
    run_wasm(&wasm_module, foreigns, system, ForeignBindings::empty())
        .expect("execution succeeded");
    assert_eq!(io.output(), b"Bob is 30");
}

#[test]
fn print_err_formats_to_stderr() {
    // Same staging as `Fmt/print`, routed through `/std/print_err`. MockIo captures stdout and stderr concatenated in write order, so the ordering also shows the stderr write really happened between the stdout ones.
    assert_eq!(
        run(r#"
        use /std/{Fmt, Io}
        def entry() -> /std/Io({}) =>
            let a = /std/print("before;")!;
            let b = Fmt/print_err("%: %;")("code")(3)!;
            /std/print("after");
        entry()
        "#),
        b"before;code: 3;after"
    );
}

#[test]
fn print_constant_args_collapses_at_anf() {
    // The fully-constant case: every input to `Fmt/print` is a literal, so the ANF `evaluate` pass runs the *entire* program at compile time and residualizes the one effect boundary — the formatted bytes reach the host write as one constant, the `Parse` combinator web and `Fmt`'s parser are pruned, and only the `/std/print` → `Handle/write` plumbing reaches codegen.
    let source = r#"
        use /std/{Fmt}

        Fmt/print("x = %, s = %\n")(42)("hello")
        "#;

    let entrypoint = source
        .parse::<Entrypoint>()
        .expect("failed to parse source");

    let mut anf_optm = None;
    let mut cps_optm = None;

    let (wasm_module, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| match stage {
            Stage::AnfOptm(module) => anf_optm = Some(module.clone()),
            Stage::CpsOptm(module) => cps_optm = Some(format!("{module}")),
            _ => {}
        },
    )
    .expect("compile succeeded");

    let anf = anf_optm.expect("Stage::AnfOptm observed");
    // "x = 42, s = hello\n", already formatted, as the message of the host write itself: `print` is an `Io`-returning wrapper and inlines away with the rest, so what survives is the write inside the description thunk it erases to, and no write takes a piece of the message. The library's own writes stay beside it, over messages they are handed, and dead spine leftovers linger in the entry block (pruning drops items, not block statements) — the CPS sweep below is where they must be gone.
    let messages = host_writes(&anf).into_iter().flatten().collect::<Vec<_>>();
    assert!(
        !messages.is_empty()
            && messages
                .iter()
                .all(|message| message == b"x = 42, s = hello\n"),
        "expected the formatted bytes as the one constant a host write takes, got {messages:?}:\n{anf}",
    );
    let anf = anf.to_string();
    assert!(
        !names_parse_code(&anf),
        "expected the parser web pruned, got:\n{anf}",
    );

    let cps = cps_optm.expect("Stage::CpsOptm observed");
    assert!(
        !cps.contains("/std/Fmt/") && !cps.contains("/std/Parse/"),
        "expected no formatter in the optimized CPS, got:\n{cps}",
    );

    let (system, io) = MockHost::builder().build();
    run_wasm(&wasm_module, foreigns, system, ForeignBindings::empty())
        .expect("execution succeeded");
    assert_eq!(io.output(), b"x = 42, s = hello\n");
}

/// The partial-evaluation gate: `Fmt/print("literal")` with constant arguments collapses at the arena level — the emitted CPS carries no `/std/Fmt/` or `/std/Parse/` machinery, just the residual host call chain.
#[test]
fn constant_args_leave_no_formatter_in_cps() {
    let source = r#"/std/Fmt/print("hello world")"#;
    assert_eq!(run(source), b"hello world".to_vec());

    let cps_optm = cps_optm(source);
    assert!(
        !cps_optm.contains("/std/Fmt/") && !cps_optm.contains("/std/Parse/"),
        "the format machinery must collapse at compile time:\n{}",
        &cps_optm[..cps_optm.len().min(4000)]
    );
}

/// A format the evaluator declines, one past its step budget, is left to the CPS optimizer, which specializes the formatter itself: no host write of the optimized ANF takes the format as a constant, and the program compiles and prints it.
#[test]
fn a_format_past_the_evaluators_budget_still_prints() {
    let text = "a".repeat(2000);
    let source = format!(r#"/std/Fmt/print("{text}")"#);

    assert!(
        !host_writes(&anf_optm(&source)).contains(&Some(text.clone().into_bytes())),
        "the evaluator folded a format past its step budget",
    );
    assert_eq!(run(&source), text.into_bytes());
}

/// Runtime arguments: the parse of the literal directive spine still runs at compile time — the residual is the specialized first-order chain.
#[test]
fn runtime_args_leave_no_formatter_in_cps() {
    let source = r#"
        use /std/{Fmt, Nat, List, Proc}
        def entry() -> /std/Io({}) =>
            Fmt/print("count: %")(Nat/to_str(List/length(Proc/args()!)));
        entry()
        "#;
    assert_eq!(run(source), b"count: 0".to_vec());

    let cps_optm = cps_optm(source);
    assert!(
        !cps_optm.contains("/std/Fmt/") && !cps_optm.contains("/std/Parse/"),
        "the parse of the literal spine must collapse at compile time:\n{}",
        &cps_optm[..cps_optm.len().min(4000)]
    );
}

/// A format string the program reads at run time has a type nothing can reduce, and the refusal spells that type as written — `format_type_with(Str, Fmt/parse(s))` — rather than as the unfolded definition stuck on `s`, which is what the reduced form is.
#[test]
fn a_runtime_format_string_is_refused_by_its_written_type() {
    let refused = error(
        r#"
        use /std/{Str, Fmt, Io, Proc}

        def entry() -> /std/Io({}) =>
            match Io/Try/run(Io/read(Proc/stdin, 1024))!
            | success(bytes(bytes, @_)) =>
                match Str/try_of_bytes(bytes)
                | success(s) => Fmt/print(s)(3)
                | failure(_) => /std/print("invalid input")
                end
            | success(ended()) => /std/print("invalid input")
            | failure(_) => /std/print("invalid input")
            end;
        entry()
        "#,
    );

    assert!(refused.contains("not a function"), "{refused}");
    assert!(
        refused.contains("applied: a term of type `Fmt/format_type_with(Io({}), Fmt/parse(s))`"),
        "the type as written:\n{refused}"
    );
    assert!(
        refused.contains("which does not reduce to a function type"),
        "{refused}"
    );
}

/// The type of a call is worked out past the format it was read by: `Fmt/render("…")(key)` is a `Str`, and a constructor whose parameter it decides is handed that, with nothing left of the format, after one place or two.
#[test]
fn a_type_read_off_a_format_keeps_nothing_of_it() {
    for (format, handed) in [
        ("the key % is written twice", "(key)"),
        ("the key % is written % times", "(key)(key)"),
    ] {
        let printed = core_elab(&format!(
            r#"
            use /std/{{Str, Nat, Result, Fmt, print}}

            def f(key: Str) -> Result(Str, Nat) => Result/failure(Fmt/render("{format}"){handed});
            print(match f("a") | success(_) => "" | failure(e) => e end)
            "#
        ));

        assert!(printed.contains("/std/Fmt/render"), "{printed}");
        assert!(!printed.contains("format_type_with"), "{format}");
    }
}

/// It is worked out no further than the recursion that reads the format: a name handed to that recursion is the name the type keeps.
#[test]
fn a_type_read_off_a_recursion_keeps_the_name_it_was_handed() {
    let printed = core_elab(
        r#"
        use /std/{Str, Nat, Result, print}

        def Told: Type = Str;
        induct Form: Type | done() | part(Form) end
        def shaped(T: Type, form: Form) -> Type =>
            match form | done() => T | part(rest) => (Str) -> shaped(T, rest) end;
        def told(form: Form) -> shaped(Told, form) =>
            match form | done() => "" | part(rest) => (_) => told(rest) end;
        def f(key: Str) -> Result(Str, Nat) =>
            Result/failure(told(Form/part(Form/part(Form/done())))(key)(key));
        print(match f("a") | success(_) => "" | failure(e) => e end)
        "#,
    );

    assert!(printed.contains("@/Told,"), "{printed}");
}
