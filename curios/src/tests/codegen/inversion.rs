//! A structural recursion is a loop: each `/std` function written as a recursion on one peel, and one of a program that answers a float, enters a worker after the ANF optimizer, which takes the levels in turn and which the CPS optimizer makes a loop, so it keeps no frame a level.

use {
    crate::test_support::*,
    curios_anf::{BlockId, Rhs, Statement},
    curios_common::fill,
    curios_module::RootSource,
    curios_pipeline::{Judging, Stage, compile_with_prelude},
    curios_surface::Entrypoint,
};

/// A program reaching each recursion of [`RECURSIONS`] on text its first argument gives, so no stage folds them away.
const PROGRAM: &str = r#"
    use /std/{Str, Nat, List, Option, Result, Io, Proc, Fmt, Bytes, Flt}
    use /std/Tui/{Style, Frame, View}
    use /std/http/{Url, Field}
    let power_of_ten(n: Nat) -> Flt =>
        match n | 0 => +1.0 | k + 1 => power_of_ten(k) * +10.0 end;
    let execute() -> Io/Try(Str, {}) =>
        let arguments = Proc/args()!;
        let bytes = Option/to_result(List/first(arguments), "no input")!;
        let s = Result/map_failure(Str/try_of_bytes(bytes), (_) => "invalid utf-8")!;
        let n = Str/length(s);
        let _ = Fmt/print("%\n")(Bytes/to_nat(bytes) % 1000003)!;
        let _ = Fmt/print("%\n")(Flt/to_str(power_of_ten(n)))!;
        let cropped = View/crop(View/text(Style/plain, s), n / 2, 0);
        let fitted = View/fit(cropped, View/width(cropped), View/height(cropped));
        let _ = Fmt/print("%\n")(Str/join(Frame/to_lines(Frame/of_view(fitted)), "/"))!;
        let escaped = Url/escaped(s);
        let _ = Fmt/print("%\n")(Option/unwrap_or(Field/Value/try_to_str(Field/Value/append(escaped, escaped)), ""))!;
        Io/Try/pure(());
    execute()
"#;

/// The functions written as a recursion on one peel, by the name each is erased under: of `/std`, a run's bytes read as a number, a frame's leading tiles dropped, a field value escaped, and one value's octets put ahead of another's; and of the program, a power of ten, whose answer is a float, which no such recursion of `/std` answers.
const RECURSIONS: [&str; 5] = [
    "/std/Bytes/to_nat/walk",
    "/std/Tui/Frame/drop_upto",
    "/std/http/Url/escaped_bytes",
    "/std/http/Field/Value/prepended",
    "/power_of_ten",
];

/// The module `source` is optimized into in ANF, and the one CPS emits from.
fn optimized(source: &str) -> (curios_anf::Module, curios_cps::Module) {
    let entrypoint = source.parse::<Entrypoint>().expect("fixture parses");
    let (mut anf, mut cps) = (None, None);
    compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| match stage {
            Stage::AnfOptm(module) => anf = Some(module.clone()),
            Stage::CpsOptm(module) => cps = Some(module.clone()),
            _ => {}
        },
    )
    .expect("fixture compiles");
    (
        anf.expect("the pipeline observes anf-optm"),
        cps.expect("the pipeline observes cps-optm"),
    )
}

/// Whether `body` is the loop an inversion makes: it ends by entering the worker the recursion became, named for it with `@loop`.
fn is_loop(module: &curios_anf::Module, body: BlockId) -> bool {
    let Some(&last) = module.block(body).and_then(|block| block.statements.last()) else {
        return false;
    };
    matches!(
        module.statement(last),
        Some(Statement::Let {
            rhs: Rhs::Apply {
                callee: curios_anf::Atom::Function(worker),
                ..
            },
            ..
        }) if module
            .function(*worker)
            .and_then(|worker| worker.debug_name.as_deref())
            .is_some_and(|name| name.ends_with("@loop"))
    )
}

/// The bodies of the functions of `module` named `name`, copies of one keeping its name.
fn bodies_of(module: &curios_anf::Module, name: &str) -> Vec<BlockId> {
    module
        .function_ids()
        .filter_map(|id| module.function(id))
        .filter(|function| function.debug_name.as_deref() == Some(name))
        .map(|function| function.body)
        .collect()
}

#[test]
fn every_recursion_on_one_peel_is_a_loop_and_keeps_no_twin() {
    let (anf, cps) = optimized(PROGRAM);
    for name in RECURSIONS {
        let bodies = bodies_of(&anf, name);
        assert!(!bodies.is_empty(), "{name} is in the program:\n{anf}");
        assert!(
            bodies.iter().all(|&body| is_loop(&anf, body)),
            "{name} is a loop:\n{anf}"
        );
        assert!(
            cps.live_functions()
                .filter(|(_, definition)| definition.debug_name.as_deref() == Some(name))
                .all(|(function, _)| cps.twin(function).is_none()),
            "{name} keeps no twin:\n{cps}"
        );
    }
}

/// A recursion on one peel closed by `&&`, by `||` or by a program's own conjunction stops at the first level its first operand decides, so it is no loop over every level, where one closed by a function that reads both is.
#[test]
fn a_recursion_a_conjunction_closes_runs_no_level_past_the_one_that_decides() {
    for (closed, every) in [
        ("m == a && held(m, a)", false),
        ("m == a || held(m, a)", false),
        ("both(m == a, held(m, a))", false),
        ("turned(m == a, held(m, a))", true),
    ] {
        let (anf, _) = optimized(&fill!(
            r#"
            use /std/{Nat, List, Bool, Io, Proc, print}
            let both(a: Bool, b: Bool) -> Bool => match a | true => b | false => false end;
            let turned(a: Bool, b: Bool) -> Bool => match a | true => Bool/not(b) | false => Bool/not(b) end;
            let held(n: Nat, a: Nat) -> Bool => match n | 0 => true | m + 1 => ${closed} end;
            let program() -> Io({}) =>
                let arguments = Proc/args()!;
                print(Bool/to_str(held(List/length(arguments), 7)));
            program()
            "#,
            closed
        ));
        let bodies = bodies_of(&anf, "/held");
        assert!(!bodies.is_empty(), "`held` is in the program:\n{anf}");
        assert!(
            bodies.iter().all(|&body| is_loop(&anf, body) == every),
            "`{closed}` runs every level: {every}\n{anf}"
        );
    }
}

/// A recursion copied for the constructor it is handed is a loop as the recursion is: the copy binds the literal ahead of its dispatch, and what the arms it did not take captured is no use of anything. The second style is one the program picks as it runs, which copies nothing.
#[test]
fn a_recursion_copied_for_a_literal_constructor_is_a_loop() {
    for style in [
        "Style/plain(3)",
        "match count == 0 | true => Style/plain(3) | false => Style/loud(3) end",
    ] {
        let (anf, _) = optimized(&fill!(
            r#"
            use /std/{Nat, List, Bool, Io, Proc, print}
            induct Style: pub Type
            | plain(by: Nat)
            | loud(by: Nat)
            end
            let fold(s: Style, n: Nat) -> Nat =>
                match n
                | 0 => 1
                | p + 1 =>
                    let r = fold(s, p);
                    match s
                    | plain(by) => (r * by + 1) % 1000
                    | loud(by) => (r * by + 2) % 1000
                    end
                end;
            let program() -> Io({}) =>
                let arguments = Proc/args()!;
                let count = List/length(arguments);
                print(Nat/to_str(fold(${style}, count)));
            program()
            "#,
            style = style
        ));
        let bodies = bodies_of(&anf, "/fold");
        assert!(!bodies.is_empty(), "`fold` is in the program:\n{anf}");
        assert!(
            bodies.iter().all(|&body| is_loop(&anf, body)),
            "`fold` over {style} is a loop:\n{anf}"
        );
    }
}

/// What a turn hands on decides which copy answers it: a recursion handed one constructor that hands on another takes one level of the first and every level after of the second. The control hands on what it was handed.
#[test]
fn a_recursion_copied_for_one_constructor_answers_another_by_the_original() {
    for (handed, answer) in [("Style/loud(3)", "160"), ("s", "121")] {
        let printed = run_raw(
            &fill!(
                r#"
                use /std/{Nat, List, Io, Proc, print}
                induct Style: pub Type
                | plain(by: Nat)
                | loud(by: Nat)
                end
                let fold(s: Style, n: Nat) -> Nat =>
                    match n
                    | 0 => 1
                    | p + 1 =>
                        let r = fold(${handed}, p);
                        match s
                        | plain(by) => (r * by + 1) % 1000
                        | loud(by) => (r * by + 2) % 1000
                        end
                    end;
                let program() -> Io({}) =>
                    let arguments = Proc/args()!;
                    print(Nat/to_str(fold(Style/plain(3), List/length(arguments))));
                program()
                "#,
                handed
            ),
            &["a", "b", "c", "d"],
        );
        assert_eq!(printed, answer.as_bytes(), "`fold` handing on `{handed}`");
    }
}
