//! Unused arguments preserve ordering, effects and captures across suspension through both Wasm paths, and a parameter read only to build its own next value is no use.
use {
    crate::test_support::*,
    curios_binaryen::{NameSection, optimize},
    curios_module::RootSource,
    curios_native::{Compiled, ForeignBindings, test_support::*},
    curios_pipeline::{Judging, Stage, compile_with_prelude},
    curios_surface::Entrypoint,
    curios_wasm::{Names, to_bytes},
};

/// A loop parameter whose one reader builds its own next value is dead, and so is that work: `seen`, a hidden argument carrying what the walk has read, is read only by the append that hands it back as the next `seen`, so the loop takes neither the parameter nor the append. With the append gone no byte is read, so the loop carries the bytes' length and its count alone.
#[test]
fn a_parameter_read_only_to_build_its_own_next_value_is_dead() {
    let source = r#"
        use /std/{Nat, Bytes, Proc}
        def count(b: Bytes, k: Nat, @seen: Bytes) -> Nat =>
            match b
            | 0x[] => k
            | 0x[h, ..t] => count(t, k + 1, @0x[..seen, h])
            end;
        def entry() -> /std/Io({}) =>
            let bytes = Proc/program()!;
            /std/print(Nat/to_str(count(bytes, 0, @0x[])));
        entry()
        "#;
    let entrypoint = source.parse::<Entrypoint>().unwrap();
    let mut captured = None;
    let (wasm, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| {
            if let Stage::CpsOptm(module) = stage {
                captured = Some(module.clone());
            }
        },
    )
    .expect("the count compiles");
    let module = captured.expect("the pipeline observes cps-optm");
    let count = module
        .continuation_ids()
        .find(|&id| module.continuation(id).unwrap().debug_name.as_deref() == Some("/count"))
        .expect("the recursive count is contified");
    assert_eq!(
        module.continuation(count).unwrap().params.len(),
        2,
        "the loop carries the bytes' length and the count: {module}"
    );

    let compiled = to_compiled(&wasm, foreigns).expect("the count compiles to a program");
    let (system, io) = MockHost::builder().args(["abcd"]).build();
    assert_eq!(compiled.run(system, ForeignBindings::empty()), Ok(0));
    assert_eq!(io.output(), b"4");
}

fn answers(source: &str, expected: [&str; 4]) {
    let (module, foreigns) = compile_raw_program(source);
    let raw = to_bytes(&module, Names::Written).expect("the module keeps to its engines' limits");
    let engine = test_engine();
    for bytes in [raw.clone(), optimize(raw, NameSection::Kept)] {
        let code =
            curios_cranelift::compile(engine, &bytes).expect("the module validates and compiles");
        let compiled = Compiled::of(code, foreigns.clone());
        for (n, expected) in [0, 1, 4, 8].into_iter().zip(expected) {
            let (host, io) = MockHost::builder()
                .args(named(&vec!["argument"; n]))
                .build();
            assert_eq!(compiled.run(host, ForeignBindings::empty()), Ok(0));
            assert_eq!(io.output(), expected.as_bytes(), "{n} host arguments");
            assert!(io.errors().is_empty());
        }
    }
}

#[test]
fn recursive_arguments_keep_their_positions_and_effects() {
    answers(
        r#"
        use /std/{Nat, List, Proc, Io}
        def walk(n: Nat, a: Nat, unused: Nat, b: Nat) -> Nat =>
            match n
            | 0 => a * 1000 + b
            | k + 1 => walk(k, b + 2, unused, a + 1)
            end;
        def after(_: {}, x: Nat) -> Nat => x;
        def entry() -> Io({}) =>
            let n = List/length(Proc/args()!);
            let _ = /std/print("before:")!;
            let first = walk(n, n + 3, after(/std/print("argument:")!, n + 100), n + 5);
            let _ = Io/yield()!;
            let _ = /std/print("after:")!;
            /std/print(Nat/to_str(first + walk(n + 1, n + 7, n + 200, n + 11)));
        entry()
    "#,
        [
            "before:argument:after:16013",
            "before:argument:after:19020",
            "before:argument:after:36033",
            "before:argument:after:56053",
        ],
    );
}

#[test]
fn a_nested_capture_survives_cleanup_and_suspension() {
    answers(
        r#"
        use /std/{Nat, List, Proc, Io}
        def capture(n: Nat, unused: Nat, a: Nat, b: Nat) -> (Nat) -> Nat =>
            match n
            | 0 => (x) => a * 10 + b + x
            | k + 1 => (x) => capture(k, unused, b + 2, a + 1)(x) + 1
            end;
        def entry() -> Io({}) =>
            let n = List/length(Proc/args()!);
            let f = capture(n, n + 100, n + 3, n + 5);
            let _ = /std/print("before:")!;
            let _ = Io/yield()!;
            let _ = /std/print("after:")!;
            /std/print(Nat/to_str(f(n)));
        entry()
    "#,
        [
            "before:after:35",
            "before:after:87",
            "before:after:153",
            "before:after:271",
        ],
    );
}

/// Work nothing reads goes with the value it read, and never runs on a value nobody hands. `skip` stands in a list, so it keeps the parameter it only hands itself, and what is handed there is read by nothing: a projection of a parameter the loop loses, a list grown from one, a list grown from what a dropped call answered, and a list `skip` grows from the parameter itself, which every caller leaves unhanded.
#[test]
fn work_that_nothing_reads_goes_with_the_value_it_read() {
    answers(
        r#"
        use /std/{Nat, List, Io, Proc, print}
        def skip(n: Nat, unread: Nat) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => match k % 3 | 0 => skip(k, unread) + 1 | _ + 1 => skip(k, unread) * 2 % 1000003 end
            end;
        def work(n: Nat, pair: {Nat, Nat}) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => skip(k, pair.1) + work(k, pair)
            end;
        def main() -> Io({}) =>
            let n = List/length(Proc/args()!) + 5;
            let held = List/fold([skip, Nat/add], 0, (f: (Nat, Nat) -> Nat, total: Nat) => total + f(n, n));
            print(Nat/to_str(work(n, (n, n + 1)) + held));
        main()
    "#,
        ["32", "54", "207", "1151"],
    );
    answers(
        r#"
        use /std/{Nat, List, Io, Proc, print}
        def skip(n: Nat, unread: List(Nat)) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => match k % 3 | 0 => skip(k, unread) + 1 | _ + 1 => skip(k, unread) * 2 % 1000003 end
            end;
        def sized(n: Nat, items: List(Nat)) -> Nat => n + List/length(items);
        def work(n: Nat, items: List(Nat)) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => skip(k, [0, ..items]) + work(k, items)
            end;
        def main() -> Io({}) =>
            let n = List/length(Proc/args()!) + 5;
            let held = List/fold([skip, sized], 0, (f: (Nat, List(Nat)) -> Nat, total: Nat) => total + f(n, [n]));
            print(Nat/to_str(work(n, [n]) + held));
        main()
    "#,
        ["28", "49", "199", "1139"],
    );
    answers(
        r#"
        use /std/{Nat, List, Io, Proc, print}
        def skip(n: Nat, unread: List(Nat)) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => match k % 3 | 0 => skip(k, unread) + 1 | _ + 1 => skip(k, unread) * 2 % 1000003 end
            end;
        def sized(n: Nat, items: List(Nat)) -> Nat => n + List/length(items);
        def rows(n: Nat) -> List(Nat) =>
            match n
            | 0 => []
            | k + 1 => [..rows(k), k]
            end;
        def work(n: Nat) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => skip(k, [0, ..rows(k)]) + work(k)
            end;
        def main() -> Io({}) =>
            let n = List/length(Proc/args()!) + 5;
            let held = List/fold([skip, sized], 0, (f: (Nat, List(Nat)) -> Nat, total: Nat) => total + f(n, [n]));
            print(Nat/to_str(work(n) + held));
        main()
    "#,
        ["28", "49", "199", "1139"],
    );
    answers(
        r#"
        use /std/{Nat, List, Io, Proc, print}
        def skip(n: Nat, unread: List(Nat)) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => match k % 3 | 0 => skip(k, [0, ..unread]) + 1 | _ + 1 => skip(k, [0, ..unread]) * 2 % 1000003 end
            end;
        def sized(n: Nat, items: List(Nat)) -> Nat => n + List/length(items);
        def work(n: Nat, items: List(Nat)) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => skip(k, items) + work(k, items)
            end;
        def main() -> Io({}) =>
            let n = List/length(Proc/args()!) + 5;
            let held = List/fold([skip, sized], 0, (f: (Nat, List(Nat)) -> Nat, total: Nat) => total + f(n, [n]));
            print(Nat/to_str(work(n, [n]) + held));
        main()
    "#,
        ["28", "49", "199", "1139"],
    );
}

/// A result handed back at the fields its callers read is rebuilt with nothing in the others, so work nothing reads that names one of those must not run: `r.c + 1` is handed to `skip`, which reads it nowhere, and is known to be only once `apply` is put in its place. That work goes, and the call beside it, which runs, stands.
#[test]
fn work_that_names_a_field_no_caller_reads_goes_where_the_result_is_narrowed() {
    answers(
        r#"
        use /std/{Nat, List, Io, Proc, print}

        struct Held: Type {
            a: Nat,
            b: Nat,
            c: Nat,
        }

        def skip(n: Nat, unread: Nat) -> Nat =>
            match n
            | 0 => 0
            | k + 1 => match k % 3 | 0 => skip(k, unread) + 1 | _ + 1 => skip(k, unread) * 2 % 1000003 end
            end;
        def plus(n: Nat, m: Nat) -> Nat => n + m;
        def apply(f: (Nat, Nat) -> Nat, n: Nat, m: Nat) -> Nat => f(n, m);
        def held(n: Nat) -> Held =>
            match n
            | 0 => Held { a = 1, b = 2, c = 3 }
            | k + 1 =>
                let r = held(k);
                let s = held(k);
                Held { a = (r.a + s.b) % 1000, b = r.b + 1, c = k }
            end;
        def work(n: Nat) -> Nat =>
            match n
            | 0 => 0
            | k + 1 =>
                let r = held(k);
                apply(skip, k, r.c + 1) + r.a + r.b + work(k)
            end;
        def main() -> Io({}) =>
            let n = List/length(Proc/args()!) + 5;
            print(Nat/to_str(work(n) + apply(plus, n, n)));
        main()
    "#,
        ["77", "117", "342", "1369"],
    );
}

/// Where tuples of two widths meet, the narrower is padded, and the arm that reads the wider reads the padding: no run takes it, so its block ends there, and no filler is left under an operation. The second program hands the padded tuple on whole, in code that runs, where its last slot is null and nobody reads it.
#[test]
fn a_filler_is_read_only_in_an_arm_no_run_takes() {
    let read_wider = r#"
        use /std/{Nat, List, Bool, Io, Proc, print}

        def Held(b: Bool) -> Type => match b | true => {Nat, Nat} | false => {Nat, Nat, List(Nat)} end;

        def keep(b: Bool, n: Nat) -> Bool => b;

        def weigh(b: Bool, held: Held(b), n: Nat) -> Nat =>
            match keep(true, n)
            | true =>
                match b
                | true => held.0 + held.1
                | false => held.0 + List/length(held.2)
                end
            | false => n * n % 7 + n * 3 % 11 + n * 5 % 13 + n * 7 % 17 + n * 9 % 19 + n * 11 % 23 + n * 13 % 29 + n * 15 % 31
            end;

        def step(b: Bool, n: Nat) -> Nat =>
            match b
            | true => weigh(b, (n, 1), n)
            | false => weigh(b, (n, 2, [n, n]), n)
            end;

        def main() -> Io({}) =>
            let n = List/length(Proc/args()!) + 5;
            match keep(true, n)
            | true => print(Nat/to_str(step(n % 2 == 1, n) + step(n % 3 == 0, n)))
            | false => print("no")
            end;
        main()
    "#;
    let optimized = cps_optm_module(read_wider);
    assert!(
        !optimized
            .live_nodes()
            .flat_map(|(_, node)| curios_cps::operands(node))
            .any(|atom| matches!(atom, curios_cps::Atom::Filler)),
        "no operation reads a filler:\n{optimized}"
    );
    answers(read_wider, ["13", "15", "20", "29"]);

    answers(
        r#"
        use /std/{Nat, List, Bool, Io, Proc, print}

        def Held(b: Bool) -> Type => match b | true => {Nat, Nat} | false => {Nat, Nat, List(Nat)} end;

        def keep(b: Bool, n: Nat) -> Bool => b;

        def read(n: Nat, b: Bool, held: Held(b)) -> Nat =>
            match n
            | 0 =>
                match b
                | true => held.0 + held.1
                | false => held.0 + List/length(held.2)
                end
            | k + 1 => match k % 3 | 0 => read(k, b, held) + 1 | _ + 1 => read(k, b, held) * 2 % 1000003 end
            end;

        def other(n: Nat, b: Bool, held: Held(b)) -> Nat => n;

        def weigh(b: Bool, held: Held(b), n: Nat) -> Nat =>
            match keep(true, n)
            | true => read(n, b, held)
            | false => n * n % 7 + n * 3 % 11 + n * 5 % 13 + n * 7 % 17 + n * 9 % 19 + n * 11 % 23 + n * 13 % 29 + n * 15 % 31
            end;

        def step(b: Bool, n: Nat) -> Nat =>
            match b
            | true => weigh(b, (n, 1), n)
            | false => weigh(b, (n, 2, [n, n]), n)
            end;

        def main() -> Io({}) =>
            let n = List/length(Proc/args()!) + 5;
            let held = List/fold([read, other], 0, (f: (n: Nat, b: Bool, held: Held(b)) -> Nat, total: Nat) => total + f(n, true, (n, 1)));
            match keep(true, n)
            | true => print(Nat/to_str(step(n % 2 == 1, n) + step(n % 3 == 0, n) + held))
            | false => print("no")
            end;
        main()
    "#,
        ["187", "418", "2181", "12044"],
    );
}
