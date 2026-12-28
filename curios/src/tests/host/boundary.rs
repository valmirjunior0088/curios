//! What a program makes of a host's reply. A reply is a value of its wire type because whatever answered the row lowered it as one, so the program checks nothing where it receives one: the library reads the status as the outcome it names, whatever the status. Each failure here is answered at its row's type by a front over the mock host, and reaches the program through the adapter every host answers by.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_abi::{Ended, ErrnoCodes, Failure, Handle, HostFront, HostOp, Refusal, StatusCodes},
    curios_native::{ForeignBindings, test_support::*},
};

/// Run `source` against `host`, every call of `row` failing with `failure`.
fn failing(source: &str, host: MockHost, row: HostOp, failure: Failure) -> Result<u8, String> {
    let compiled = compile(source).expect("the program compiles");

    compiled
        .run(
            Failing {
                behind: host,
                row,
                failure,
            },
            ForeignBindings::empty(),
        )
        .map_err(|stop| stop.to_string())
}

/// What `source` wrote when every call of `row` failed with `failure`.
fn written(source: &str, row: HostOp, failure: Failure) -> Vec<u8> {
    let (host, io) = MockHost::builder().build();

    failing(source, host, row, failure).expect("the reply is the program's to read");
    io.output()
}

const OPEN: &str = r#"
    def entry() -> /std/Io({}) =>
        let r = /std/Io/Try/run(/std/Io/Try/scope((s) => let _ = /std/File/open(s, /std/Path/of_str("a.txt"), /std/File/Mode/read())!; /std/Io/Try/pure(())))!;
        match r
        | success(_) => /std/print("opened")
        | failure(e) => /std/print(/std/Show/show(e))
        end;
    entry()
"#;

/// The reader has no status it cannot read: one an open is not expected to answer is the failure it names all the same.
#[test]
fn a_status_a_row_is_not_expected_to_answer_is_the_failure_it_names() {
    assert_eq!(
        written(OPEN, HostOp::FileOpen, Failure::ConnectionReset,),
        b"a.txt: the connection was reset"
    );
}

/// A status past every named one, and past the largest errno an operating system reports, is still a failure, carried as the number it is.
#[test]
fn a_status_no_failure_is_named_by_is_carried_as_its_number() {
    let past = StatusCodes::ERRNO_MAX + 1;

    assert_eq!(
        written(
            OPEN,
            HostOp::FileOpen,
            Failure::Other(
                u32::try_from(past).expect("an errno past the largest still fits its carrier")
            ),
        ),
        format!("a.txt: the system's error {past}").into_bytes()
    );
}

/// The system's own `EINVAL` is told as its number: what the library names is what no system was asked.
#[test]
fn the_systems_own_refusal_of_an_argument_keeps_its_number() {
    assert_eq!(
        written(OPEN, HostOp::FileOpen, Failure::Other(ErrnoCodes::EINVAL)),
        b"a.txt: the system's error 22"
    );
}

/// The runtime spells a failure as the library shows it: each a program can be answered, as the program prints it after the path it asked for. `WouldBlock` is waited on, and is no error of the library's.
#[test]
fn a_failure_reads_alike_from_the_runtime_and_from_the_library() {
    let program = compile(OPEN).expect("the program compiles");
    let failures = Failure::NAMED
        .iter()
        .copied()
        .filter(|failure| *failure != Failure::WouldBlock)
        .chain([Failure::Other(5)]);

    for failure in failures {
        let (host, io) = MockHost::builder().build();
        program
            .run(
                Failing {
                    behind: host,
                    row: HostOp::FileOpen,
                    failure,
                },
                ForeignBindings::empty(),
            )
            .expect("the program runs");
        assert_eq!(
            String::from_utf8_lossy(&io.output()),
            format!("a.txt: {failure}")
        );
    }
}

/// A write the host answers would block took the whole of its message and still holds some of it, so the library waits on a flush of the handle and never sends the write again: the write succeeds once the flush drains.
#[test]
fn a_write_the_host_answers_would_block_is_handed_on_by_a_flush() {
    let code = failing(
        r#"
        use /std/{Io, Proc}
        def entry() -> /std/Io({}) =>
            let r = Io/Try/run(Io/write(Proc/stdout, 0x[0x41]))!;
            match r | success(_) => Proc/exit(@{}, 0) | failure(_) => Proc/exit(@{}, 7) end;
        entry()
        "#,
        MockHost::builder().build().0,
        HostOp::HandleWrite,
        Failure::WouldBlock,
    );

    assert_eq!(code, Ok(0));
}

/// A host with no randomness to give, and with no answer filed under any handle; every other row is answered as the mock host behind it answers.
struct Refusing(MockHost);

impl HostFront for Refusing {
    type Behind = MockHost;

    fn behind(&self) -> &MockHost {
        &self.0
    }

    fn rand_word(&self) -> Result<u64, Refusal> {
        Err(Refusal("the system gave no randomness".to_string()))
    }

    fn settled(&self, _h: Handle, _cut: bool) -> Result<Option<Ended>, Refusal> {
        Err(Refusal("no answer is filed under the handle".to_string()))
    }
}

/// How the program whose entry is `body` was stopped under [`Refusing`].
fn stopped(body: &str) -> String {
    let source = format!("def entry() -> /std/Io({{}}) =>\n{body};\nentry()");

    compile(&source)
        .expect("the program compiles")
        .run(
            Refusing(MockHost::builder().build().0),
            ForeignBindings::empty(),
        )
        .expect_err("the host refuses the call")
        .to_string()
}

/// A host that cannot answer a row with no failure to report stops the program saying why, and names no row: the row is a private declaration of the library's.
#[test]
fn a_row_the_host_cannot_answer_stops_the_program_in_the_host_s_words() {
    assert_eq!(
        stopped("let _ = /std/rand/bytes(8)!; /std/Io/pure(())"),
        "host failure: the system gave no randomness"
    );
}

/// A call that asks again for an answer its host holds under no handle is stopped as a defect of Curios's own, which says where to report it: the token it hands over is the one its own filing answered, so neither the program nor the machine brings it about.
#[test]
fn an_answer_the_host_no_longer_holds_is_a_defect_and_no_failure_of_the_machine() {
    let refusal = stopped(
        r#"let _ = /std/Io/Try/run(/std/Io/Try/scope((s) => let _ = /std/tcp/Socket/connect(s, "example.com", /std/tcp/Port/of(80), /std/time/Duration/zero)!; /std/Io/Try/pure(())))!; /std/Io/pure(())"#,
    );

    assert!(
        refusal.starts_with("runtime refusal: ")
            && refusal.contains(": no answer is filed under the handle; a bug in Curios: "),
        "{refusal}"
    );
}

/// A description that is never performed makes no call.
#[test]
fn an_io_never_performed_asks_the_host_nothing() {
    let (host, io) = MockHost::builder().build();
    let compiled = compile(
        r#"
        use /std/{Io}
        def unused: Io({}) = /std/print("performed");
        /std/print("done")
        "#,
    )
    .expect("the program compiles");

    compiled
        .run(host, ForeignBindings::empty())
        .expect("the program runs");
    assert_eq!(io.output(), b"done");
}

/// A row is private to the module that reads it, so no program reaches one unread: naming it is refused where the name is written.
#[test]
fn a_program_cannot_name_a_row_the_library_declares() {
    let refusal = typecheck(
        r#"
        use /std/Proc/{proc_args}
        /std/print("unread")
        "#,
    )
    .expect_err("the row is private to `/std/Proc`");

    assert!(
        refusal.contains("`proc_args` is private to `/std/Proc`"),
        "{refusal}"
    );
}
