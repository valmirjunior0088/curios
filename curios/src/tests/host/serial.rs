//! A serial port through `/std/Serial`, against scripted devices: the frame an open asks for, a command written and a line read under the bracket, the drain the bracket ends a good body with, the lines and the input discard, the refusals, and the devices the host lists.
//!
//! The host's tags are spelled as numbers, since this crate names no `curios-abi` constant: parity none is 0 and even 1, flow control none is 0 and hardware 1, and the controls DTR, RTS and the input discard are 0, 1 and 2.

use {
    crate::test_support::*,
    curios_common::fill,
    curios_native::{ForeignBindings, test_support::*},
};

// `config` asks for the frame nearly every device speaks, and a written `Config` reaches the host setting for setting.
#[test]
fn an_open_asks_the_host_for_the_configured_speed_and_frame() {
    let source = r#"
        use /std/{Show, Io, Path, Serial}
        let port: Path = Path/of_str("/dev/ttyUSB0");
        let custom: Serial/Config =
            Serial/Config {
                baud = Serial/Baud/of(9600),
                data_bits = Serial/DataBits/seven(),
                parity = Serial/Parity/even(),
                stop_bits = Serial/StopBits/two(),
                flow = Serial/Flow/hardware(),
            };
        let open_close(c: Serial/Config) -> Io/Try(Io/Error, {}) =>
            Io/Try/scope((scope) =>
                let _ = Serial/open(scope, port, c)!;
                Io/Try/pure(()));
        let program() -> Io/Try(Io/Error, {}) =>
            let _ = open_close(Serial/config(Serial/Baud/of(115200)))!;
            open_close(custom);
        let entry() -> /std/Io({}) =>
            match Io/Try/run(program())!
            | success(_) => /std/print("closed")
            | failure(e) => /std/print(Show/show(e))
            end;
        entry()
        "#;

    let (system, io) = MockHost::builder()
        .serial([("/dev/ttyUSB0", Vec::<&str>::new())])
        .build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"closed");
    assert_eq!(
        io.serial_opens(),
        vec![
            (b"/dev/ttyUSB0".to_vec(), [115_200, 8, 0, 1, 0]),
            (b"/dev/ttyUSB0".to_vec(), [9600, 7, 1, 2, 1]),
        ]
    );
}

// In a scope, a command lands on the device whole and the reply is read as one line across two arrivals: the reader suspends between the carriage return and the newline, the host's wait brings the second, and the line ending is dropped whole. The body flushes the port before the scope closes it, which waits for the device as well.
#[test]
fn a_command_lands_whole_and_its_reply_line_is_read_across_arrivals() {
    let source = r#"
        use /std/{Str, Bytes, Option, Show, Io, Path, Serial, Proc}
        use /std/ops/{Monad}
        let exchange(s: Serial) -> Io/Try(Io/Error, Bytes) =>
            let _ = Io/write(s, Str/to_bytes("AT\r\n"))!;
            let input = Io/Reader/new(s)!;
            let line = Io/Reader/line(input)!;
            let _ = Io/flush(s)!;
            Io/Try/pure(Option/unwrap_or(line, 0x[]));
        let program() -> Io({}) =>
            let r = Io/Try/run(Io/Try/scope((scope) => let opened = Serial/open(scope, Path/of_str("/dev/ttyUSB0"), Serial/config(Serial/Baud/of(115200)))!; exchange(opened)))!;
            match r
            | success(line) => Io/bind(Io/Try/run(Io/write(Proc/stdout, line)), (_) => Io/pure(()))
            | failure(e) => /std/print(Show/show(e))
            end;
        program()
        "#;

    let (system, io) = MockHost::builder()
        .serial([("/dev/ttyUSB0", vec!["OK\r", "\n"])])
        .build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"OK");
    assert_eq!(io.serial_written(b"/dev/ttyUSB0"), b"AT\r\n");
    assert_eq!(io.serial_drains(), vec![b"/dev/ttyUSB0".to_vec()]);
}

// A scope closes its port without a drain: a body that fails answers its failure, and what it wrote is the close's to discard.
#[test]
fn a_scope_closes_its_port_without_a_drain() {
    let source = r#"
        use /std/{Str, Show, Io, Path, Serial}
        use /std/ops/{Monad}
        let failing(s: Serial) -> Io/Try(Io/Error, {}) =>
            let _ = Io/write(s, Str/to_bytes("AT\r\n"))!;
            Io/Try/raise(Io/Error/of(Io/Error/not_found()));
        let program() -> Io({}) =>
            let r = Io/Try/run(Io/Try/scope((scope) => let opened = Serial/open(scope, Path/of_str("/dev/ttyUSB0"), Serial/config(Serial/Baud/of(115200)))!; failing(opened)))!;
            match r
            | success(_) => /std/print("drained")
            | failure(e) => /std/print(Show/show(e))
            end;
        program()
        "#;

    let (system, io) = MockHost::builder()
        .serial([("/dev/ttyUSB0", Vec::<&str>::new())])
        .build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"nothing is there");
    assert_eq!(io.serial_written(b"/dev/ttyUSB0"), b"AT\r\n");
    assert!(io.serial_drains().is_empty());
}

// The lines are driven in the order the program asks, and a discard once the board has booted drops its banner, so the first line read is the one that arrives after it.
#[test]
fn the_lines_are_driven_in_order_and_a_discard_drops_the_boot_banner() {
    let source = r#"
        use /std/{Bytes, Option, Show, Io, Path, Serial, Proc}
        use /std/ops/{Monad}
        let reset(s: Serial) -> Io/Try(Io/Error, Bytes) =>
            let _ = Serial/set_dtr(s, false)!;
            let _ = Serial/set_rts(s, true)!;
            let _ = Serial/set_dtr(s, true)!;
            let _ = Serial/discard_input(s)!;
            let input = Io/Reader/new(s)!;
            let line = Io/Reader/line(input)!;
            Io/Try/pure(Option/unwrap_or(line, 0x[]));
        let program() -> Io({}) =>
            let r = Io/Try/run(Io/Try/scope((scope) => let opened = Serial/open(scope, Path/of_str("/dev/ttyUSB0"), Serial/config(Serial/Baud/of(115200)))!; reset(opened)))!;
            match r
            | success(line) => Io/bind(Io/Try/run(Io/write(Proc/stdout, line)), (_) => Io/pure(()))
            | failure(e) => /std/print(Show/show(e))
            end;
        program()
        "#;

    let (system, io) = MockHost::builder()
        .serial([("/dev/ttyUSB0", vec!["boot banner\r\n", "ready\r\n"])])
        .build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"ready");
    assert_eq!(
        io.serial_controls(),
        vec![(0, false), (1, true), (0, true), (2, false)]
    );
}

// An unscripted device is `not_found`. A frame or a speed outside the row's ranges is one no `Serial/Config` holds: five data bits, a speed of zero and one past 32 bits are refused where they are written, and a speed read at run time is decided by `Baud/try_of`.
#[test]
fn opens_are_refused_by_name() {
    let source = r#"
        use /std/{Nat, Option, Str, Result, Show, Io, Path, Serial}
        let elsewhere: Path = Path/of_str("/dev/ttyACM9");
        let _fastest: Serial/Config = Serial/config(Serial/Baud/of(4294967295));
        let _read(speed: Nat) -> Option(Serial/Config) =>
            Option/map(Serial/Baud/try_of(speed), Serial/config);
        let shown(@A: Type, r: Result(Io/Error, A)) -> Str =>
            match r | success(_) => "ok" | failure(e) => Show/show(e) end;
        let program() -> Io({}) =>
            let missing = Io/Try/run(Io/Try/scope((scope) => let _ = Serial/open(scope, elsewhere, Serial/config(Serial/Baud/of(9600)))!; Io/Try/pure(())))!;
            /std/print(shown(missing));
        program()
        "#;

    let (system, io) = MockHost::builder()
        .serial([("/dev/ttyUSB0", Vec::<&str>::new())])
        .build();
    run_text(source, system).expect("expected result");
    assert_eq!(io.output(), b"/dev/ttyACM9: nothing is there");

    let framed = error(
        r#"
        use /std/{Io, Serial}
        let framed: Serial/Config = Serial/Config { ..Serial/config(Serial/Baud/of(9600)), data_bits = 5 };
        Io/pure(())
        "#,
    );
    assert!(framed.contains("Serial/DataBits"), "{framed}");

    for speed in ["0", "4294967296"] {
        let refused = error(&fill!(
            r#"
            use /std/{Io, Serial}
            let set: Serial/Config = Serial/config(Serial/Baud/of(${speed}));
            Io/pure(())
            "#,
            speed
        ));
        assert!(
            refused.contains("of `Serial/Baud/of` was not discharged"),
            "{refused}"
        );
    }
}

// `list` names the devices the host has by the paths it gives them, in byte order, and a host with none has an empty list rather than a failure.
#[test]
fn list_names_the_devices_the_host_has_and_is_empty_without_any() {
    let source = r#"
        use /std/{Str, List, Show, Io, Serial}
        let entry() -> /std/Io({}) =>
            match Io/Try/run(Serial/list())!
            | success(ports) => /std/print(Str/join(List/map(ports, (p) => Show/show(p)), ","))
            | failure(e) => /std/print(Show/show(e))
            end;
        entry()
        "#;

    let compiled = compile(source).expect("the program compiles");
    let (system, io) = MockHost::builder()
        .serial([
            ("/dev/ttyS0", Vec::<&str>::new()),
            (
                "/dev/serial/by-id/usb-Arduino_Uno_85-if00",
                Vec::<&str>::new(),
            ),
        ])
        .build();
    compiled
        .run(system, ForeignBindings::empty())
        .expect("expected result");
    assert_eq!(
        io.output(),
        b"/dev/serial/by-id/usb-Arduino_Uno_85-if00,/dev/ttyS0"
    );

    let (system, io) = MockHost::builder().build();
    compiled
        .run(system, ForeignBindings::empty())
        .expect("expected result");
    assert_eq!(io.output(), b"");
}
