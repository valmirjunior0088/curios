//! The `/std` surfaces a program reaches at runtime that need what `/std`'s own tests cannot hold: a scripted clock, a decided bound's cost over a computed subject, and a refusal.

use {crate::test_support::*, curios_native::test_support::*};

#[test]
fn flt_try_of_str_returns_option() {
    // `12.0`, `.5` (empty integer part), and `1e3` parse; `abc` is `none` → default `+4.0`. Values are truncated to `Nat` for an exact assertion: `12 + (0.5*2) + 1000 + 4`.
    //
    // The bounded `to_nat` over a *computed* subject: discharging `NonNeg` here runs `Flt/try_of_str`'s decimal narrowing at elaboration time, which is what a decided bound over a computed subject costs. It is affordable because the rank a `Nat` comparison orders its atoms by is cached on each node — see `curios-core`'s `Term::ranked`. Written the direct way deliberately, so this is the fixture that notices if it stops being affordable.
    assert_eq!(
        run(r#"
        use /std/{Nat, Flt, Str, Option, Io}
        let entry() -> /std/Io({}) =>
            let whole = Flt/to_nat(Option/unwrap_or(Flt/try_of_str("12.0"), +0.0));
            let half = Flt/to_nat(Flt/mul(Option/unwrap_or(Flt/try_of_str(".5"), +0.0), +2.0));
            let exp = Flt/to_nat(Option/unwrap_or(Flt/try_of_str("1e3"), +0.0));
            let bad = Flt/to_nat(Option/unwrap_or(Flt/try_of_str("abc"), +4.0));
            let _ = /std/print(Nat/to_str(Nat/add(Nat/add(whole, half), Nat/add(exp, bad))))!;
            /std/Io/pure(());
        entry()
        "#),
        b"1017"
    );
}

#[test]
fn clock_diff_of_two_distinct_now_readings() {
    // Two scripted monotonic readings 30 s + 400 ns apart. `time/Instant/now` referenced twice must perform two *distinct* host calls (the nullary-effect distinctness the struct-head reduction relies on), so the diff is the gap between them, not zero.
    let (system, io) = MockHost::builder().mono([(100, 500), (130, 900)]).build();
    run_text(
        r#"
        let entry() -> /std/Io({}) =>
            let a = /std/time/Instant/now()!;
            let b = /std/time/Instant/now()!;
            let d = /std/time/Instant/diff(b, a);
            let _ = /std/print(/std/Int/to_str(/std/time/Duration/to_secs(d)))!;
            /std/Io/pure(());
        entry()
        "#,
        system,
    )
    .expect("expected result");

    assert_eq!(io.output(), b"+30");
}

// `Timestamp` is the moment with a meaning: it reads the wall clock into one count of nanoseconds, compares and subtracts as that count, and shows as ISO 8601 writes it in UTC with the local offset unknown, `Z`, the fraction trimmed and a moment before 1970 as itself.
#[test]
fn a_timestamp_reads_the_wall_clock_into_one_count_and_shows_in_utc() {
    let (system, io) = MockHost::builder()
        .wall([(1_000_000_100, 500), (1_000_000_130, 900)])
        .build();
    run_text(
        r#"
        use /std/{Str, Int, Bool, Show}
        use /std/time/{Timestamp, Duration}
        let entry() -> /std/Io({}) =>
            let a = Timestamp/now()!;
            let b = Timestamp/now()!;
            /std/print(Str/join([
                Int/to_str(Duration/to_secs(Timestamp/diff(b, a))),
                Show/show(a),
                Show/show(Timestamp/of_unix_nanos(1000000001500000000)),
                Show/show(Timestamp/of_unix_nanos(-500000000)),
                Bool/to_str(a < b),
                Bool/to_str(a == Timestamp/of_unix_nanos(1000000100000000500))
            ], " "));
        entry()
        "#,
        system,
    )
    .expect("expected result");

    assert_eq!(
        io.output(),
        b"+30 2001-09-09T01:48:20.0000005Z 2001-09-09T01:46:41.5Z 1969-12-31T23:59:59.5Z true true"
    );
}

#[test]
fn clock_mono_reads_scripted_elapsed() {
    let (system, io) = MockHost::builder().mono([(2, 7), (5, 9)]).build();
    run_text(
        r#"
        let entry() -> /std/Io({}) =>
            let earlier = /std/time/Instant/now()!;
            let later = /std/time/Instant/now()!;
            let e = /std/time/Instant/diff(later, earlier);
            let _ = /std/print(/std/Int/to_str(/std/time/Duration/to_secs(e)))!;
            /std/Io/pure(());
        entry()
        "#,
        system,
    )
    .expect("expected result");

    assert_eq!(io.output(), b"+3");
}

// A handle wrapper is built beneath the module that declares it and nowhere else, so a `Socket`, a child or a stream a program holds came from a connection, a spawn or this process's own standard streams: none is made of a file's handle or a terminal's, by its literal or by a builder its module publishes. A process's `Input` and `Output` have no module of their own, and so nowhere to publish one.
#[test]
fn a_handle_wrapper_is_built_only_beneath_its_module() {
    // Each wrapper's imports, its type, its literal, and the module that would publish a builder of it, where it has one.
    let wrappers = [
        (
            "use /std/tcp/{Socket}",
            "Socket(s)",
            "Socket { h }",
            Some("Socket"),
        ),
        ("use /std/{Proc}", "Proc/Input", "Proc/Input { h }", None),
        ("use /std/{Proc}", "Proc/Output", "Proc/Output { h }", None),
        (
            "use /std/{Proc}",
            "Proc/Child(s, Proc/Stdio/inherit(), Proc/Stdio/inherit(), Proc/Stdio/inherit())",
            "Proc/Child { handle = h, to_stdin = (), from_stdout = (), from_stderr = () }",
            Some("Proc/Child"),
        ),
        (
            "use /std/{Proc}",
            "Proc/Child/Sink(s)",
            "Proc/Child/Sink { h }",
            Some("Proc/Child"),
        ),
    ];
    for (imports, wrapper, literal, module) in wrappers {
        let forged = |built: &str| {
            error(&format!(
                "{imports}\nforeign token() -> Handle;\nlet forged(s: /std/Io/Scope) -> /std/Io({wrapper}) => /std/Io/bind(token(), (h) => /std/Io/pure({built}));\n/std/print(\"unreachable\")\n"
            ))
        };

        let written = forged(literal);
        assert!(written.contains("is private to"), "{written}");
        if let Some(module) = module {
            let named = forged(&format!("{module}/of_handle(h)"));
            assert!(named.contains("has no `of_handle`"), "{named}");
        }
    }

    let pipe = error(
        "foreign token() -> Handle;\nlet forged() -> /std/Io({}) => /std/Io/bind(token(), (h) => /std/Io/bind(/std/Proc/Pipe/of_handle(h), (_) => /std/Io/pure(())));\n/std/print(\"unreachable\")\n",
    );
    assert!(pipe.contains("`Pipe` is private to `/std/Proc`"), "{pipe}");
}
