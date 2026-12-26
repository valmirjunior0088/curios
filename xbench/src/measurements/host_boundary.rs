//! What crossing between the host and a program costs, with compilation and execution captured separately.

use {
    super::*,
    crate::{Measure, Memory, Profile, phase, read, read_span, read_time, turn},
    curios::{TALLIES, emit_exe, test_support::*, to_cwasm},
    curios_common::{fill, test_support::Temporary},
    curios_module::RootSource,
    curios_native::{
        Bundle, Compiled, ForeignBindings, GuestMap, HOST_ANSWER, HOST_CALL, HOST_LIFT, HOST_LOWER,
        OsHost, start_engine, test_support::*,
    },
    curios_pipeline::{Judging, compile_with_prelude},
    curios_surface::Entrypoint,
    std::{
        fs::{self, File, OpenOptions},
        io, iter,
        os::fd::{AsFd, OwnedFd},
        path::{Path, PathBuf},
        process::{Command, Stdio},
        thread,
        time::Instant,
    },
};

/// Standard input copied to standard output a chunk at a time, through the `Io` read and write the standard streams serve.
const STREAM_COPY: &str = r#"
    use /std/{Io, Proc}
    use /std/Io/{Chunk, Try}

    let copy() -> Io({}) =>
        let c = Try/run(Io/read(Proc/stdin, 4096))!;
        match c
        | success(bytes(bytes, @_)) =>
            let _ = Try/run(Io/write(Proc/stdout, bytes))!;
            copy()
        | _ => Io/pure(())
        end;

    copy()
"#;

/// 200,000 lines printed, each a host call: what crossing the boundary costs, beside what the host takes to answer.
const PRINT_LOOP: &str = r#"
    use /std/{Nat, Io, print}

    let lines(n: Nat) -> Io({}) =>
        match n
        | 0 => Io/pure(())
        | k + 1 =>
            let () = print("line\n")!;
            lines(k)
        end;

    lines(200000)
"#;

/// [`PRINT_LOOP`] crossing nothing, an `Io/pure` where each print was: what the loop costs the guest alone, so what the print loop takes beyond it is the crossing's and the host's.
const PURE_LOOP: &str = r#"
    use /std/{Nat, Io}

    let lines(n: Nat) -> Io({}) =>
        match n
        | 0 => Io/pure(())
        | k + 1 =>
            let () = Io/pure(())!;
            lines(k)
        end;

    lines(200000)
"#;

/// The spans a host call is read apart by: the call, from the closure Wasmtime enters to its return, and its three parts.
const HOST_SPANS: [&str; 4] = [HOST_CALL, HOST_LIFT, HOST_ANSWER, HOST_LOWER];

/// The copy's input: 2,000 chunks of 256 bytes, each filled with one letter.
fn stream_chunks() -> Vec<Vec<u8>> {
    (0..2000u32)
        .map(|index| vec![b'a' + (index % 26) as u8; 256])
        .collect()
}

fn stream_host() -> (MockHost, MockIo) {
    MockHost::builder().stdin_chunks(stream_chunks()).build()
}

fn assert_stream(io: &MockIo) {
    assert_eq!(
        io.output(),
        stream_chunks().concat(),
        "the copy writes each chunk it read"
    );
    assert!(io.errors().is_empty(), "the workload writes no error");
}

/// A loop read over the real host: its name among the figures, the imports its turn needs past the loop's own, and the action a turn makes.
struct Looped {
    name: &'static str,
    imports: &'static str,
    turn: &'static str,
}

/// A turn that crosses nothing: the guest's own share of every other loop.
const PURE: Looped = Looped {
    name: "pure",
    imports: "",
    turn: "Io/pure(())",
};

/// A turn that reads the monotonic clock: numbers alone cross, and the host answers with no system call.
const CLOCK: Looped = Looped {
    name: "clock",
    imports: "use /std/time/{Instant}",
    turn: "Instant/now()",
};

/// A turn that writes no bytes to standard output: a handle and a byte string cross, and the host hands nothing on.
const EMPTY_WRITE: Looped = Looped {
    name: "empty_write",
    imports: "",
    turn: "Try/run(Io/write(Proc/stdout, 0x[]))",
};

/// A turn that prints a line of five bytes: what [`EMPTY_WRITE`] crosses, and a write the system takes.
const PRINT: Looped = Looped {
    name: "print",
    imports: "use /std/{print}",
    turn: r#"print("line\n")"#,
};

/// A turn that reads eight bytes of standard input: a byte string answered.
const READ: Looped = Looped {
    name: "read",
    imports: "",
    turn: "Try/run(Io/read(Proc/stdin, 8))",
};

/// A turn that waits on a deadline: a handle made, waited on and closed, whose reference is left for a collection to let go of.
const WAIT: Looped = Looped {
    name: "wait",
    imports: "use /std/time/{Duration}",
    turn: "Io/sleep(Duration/of_nanos(1))",
};

/// How many turns [`WAIT`] makes where the most its process holds is read: enough to take the program through several collections.
const WAITED: u64 = 100_000;

/// How many turns the smaller and the larger run of a timed loop make: what the million between take is the larger run less the smaller, a process's start and end in neither.
const TIMED: [u64; 2] = [100_000, 1_100_000];

/// How many turns the two runs of a counted loop make under the recorder: what the thousand between allocate is the larger run's count less the smaller's. The two are written in as many digits, so the loop's reading of its own arguments, which takes memory by their length, is alike in both and in neither's difference.
const COUNTED: [u64; 2] = [1_000, 2_000];

/// How long the one argument `Proc/args` answers is, in bytes, where its lowering is counted short and long.
const ARGUMENT: [(&str, usize); 2] = [("short", 1_000), ("long", 100_000)];

/// The name a counted loop's host hands it as the program's, ahead of its arguments: one name for every run, whatever directory the loop was laid out in.
const NAME: &str = "loop";

/// What a counted loop reads from and writes to where it is given nothing.
const NOWHERE: &str = "/dev/null";

/// The program a loop is: as many turns as its first argument says, each `looped`'s.
fn loop_program(looped: &Looped) -> String {
    let (imports, turn) = (looped.imports, looped.turn);

    fill!(
        r#"
        use /std/{Str, Nat, List, Option, Result, Io, Proc}
        use /std/Io/{Try}
        ${imports}

        let turns(n: Nat) -> Io({}) =>
            match n
            | 0 => Io/pure(())
            | k + 1 =>
                let _ = ${turn}!;
                turns(k)
            end;

        let execute() -> Try(Str, {}) =>
            let arguments = Proc/args()!;
            let bytes = Option/to_result(List/first(arguments), "no input")!;
            let s = Result/map_failure(Str/try_of_bytes(bytes), (_) => "invalid utf-8")!;
            let n = Option/to_result(Nat/try_of_str(Str/trim(s)), "bad input")!;
            let () = turns(n)!;
            Try/pure(());

        execute()
        "#,
        imports,
        turn
    )
}

/// `looped` compiled to an executable of its own under `root`, as `curios compile` writes one: its machine code appended to the launcher.
fn compiled(root: &Path, looped: &Looped) -> PathBuf {
    let entrypoint = loop_program(looped)
        .parse::<Entrypoint>()
        .expect("the loop parses");
    let (module, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .expect("the loop compiles");
    start_engine(GuestMap::Unwritten).expect("the engine starts");
    let program = to_cwasm(&module).expect("the loop compiles to machine code");
    let executable = root.join(looped.name);
    emit_exe(
        &Bundle {
            program,
            foreigns,
            plugins: Vec::new(),
        },
        &executable,
    )
    .expect("the loop's executable is written");

    executable
}

/// One round of the loop `name` compiled at `executable`: run as a process of its own at each size of [`TIMED`], nothing recording it, over the real host with its output to nothing, and read as `process/<name>/small`, `process/<name>/large` and, the larger less the smaller, `process/<name>/between`.
fn process_round(name: &str, executable: &Path) {
    let [small, large] = TIMED.map(|turns| {
        let start = Instant::now();
        let status = Command::new(executable)
            .arg(turns.to_string())
            .env_clear()
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .status()
            .expect("the loop starts");
        let elapsed = start.elapsed();
        assert!(status.success(), "`{name}` at {turns} turns: {status}");

        elapsed
    });
    read_time(&format!("process/{name}/small"), Some(TIMED[0]), small);
    read_time(&format!("process/{name}/large"), Some(TIMED[1]), large);
    read_time(
        &format!("process/{name}/between"),
        Some(TIMED[1] - TIMED[0]),
        large.saturating_sub(small),
    );
}

/// Where a recorded run writes its standard output.
enum Written<'a> {
    /// To nothing.
    Nowhere,
    /// To the file at the path, made afresh.
    Filed(&'a Path),
    /// To a pipe whose other end takes it whole.
    Piped,
}

/// What the recorder aggregated of `program`'s run as a phase with `arguments`, over the real host handed its standard streams: reading the file `input` names, or nothing, writing as `written` says, and writing its errors where the bench does, so a failure is told there.
fn recorded(
    program: &Compiled,
    arguments: &[String],
    input: Option<&Path>,
    written: &Written<'_>,
) -> Profile {
    let input = File::open(input.unwrap_or(Path::new(NOWHERE))).expect("the input's file opens");
    let (output, taken) = match written {
        Written::Nowhere => (
            OwnedFd::from(
                OpenOptions::new()
                    .write(true)
                    .open(NOWHERE)
                    .expect("nowhere opens"),
            ),
            None,
        ),
        Written::Filed(path) => (
            OwnedFd::from(File::create(path).expect("the output's file opens")),
            None,
        ),
        Written::Piped => {
            let (mut reader, writer) = io::pipe().expect("the output's pipe opens");
            let taken = thread::spawn(move || io::copy(&mut reader, &mut io::sink()));

            (OwnedFd::from(writer), Some(taken))
        }
    };
    let errors = io::stderr()
        .as_fd()
        .try_clone_to_owned()
        .expect("the bench's standard error is shared");
    let named = iter::once(NAME)
        .chain(arguments.iter().map(String::as_str))
        .map(|argument| argument.as_bytes().to_vec())
        .collect();
    let host = OsHost::with_streams(named, [OwnedFd::from(input), output, errors]);
    let ran = phase(TALLIES, || program.run(host, ForeignBindings::empty()));
    if let Some(taken) = taken {
        taken
            .join()
            .expect("the pipe's reader ends")
            .expect("the pipe is read");
    }
    assert_eq!(ran.answer.expect("the loop runs"), 0, "the loop answers 0");

    ran.profile
}

/// What the allocator counted inside the span `part` of a recorded run, over every call the run made.
fn part_memory(profile: &Profile, part: &str) -> Memory {
    profile
        .summaries
        .iter()
        .find(|summary| summary.name == part && summary.group.is_none())
        .unwrap_or_else(|| panic!("every run calls its host, and enters `{part}`"))
        .memory
        .expect("the bench counts what a span allocates")
}

/// What a thousand turns of `looped` allocate in each part of a host call, read as `counted/<workload>/<part>/allocated` and `counted/<workload>/<part>/allocations`: the loop compiled once and run under the recorder at each size of [`COUNTED`], reading `input` and writing as `written` says, and the larger run's counts less the smaller's.
fn counted(workload: &str, looped: &Looped, input: Option<&Path>, written: &Written<'_>) {
    let program = compiled_of(&loop_program(looped));
    let [small, large] =
        COUNTED.map(|turns| recorded(&program, &[turns.to_string()], input, written));
    let turns = COUNTED[1] - COUNTED[0];
    // The call's three parts, past the call itself.
    for part in &HOST_SPANS[1..] {
        let (fewer, more) = (part_memory(&small, part), part_memory(&large, part));
        read(
            &format!("counted/{workload}/{part}/allocated"),
            Measure::Bytes,
            Some(turns),
            more.allocated
                .checked_sub(fewer.allocated)
                .expect("more turns allocate no less"),
        );
        read(
            &format!("counted/{workload}/{part}/allocations"),
            Measure::Allocations,
            Some(turns),
            more.allocations
                .checked_sub(fewer.allocations)
                .expect("more turns allocate no less"),
        );
    }
}

/// What lowering `Proc/args`' answer allocates beside one argument of each length of [`ARGUMENT`], read as `counted/arguments/<length>/host::lower/allocated` and its `allocations`: a loop of no turns, whose one call of its host that answers a list is the reading of its arguments.
fn counted_arguments() {
    let program = compiled_of(&loop_program(&PURE));
    for (label, length) in ARGUMENT {
        let profile = recorded(
            &program,
            &["0".to_string(), "a".repeat(length)],
            None,
            &Written::Nowhere,
        );
        let memory = part_memory(&profile, HOST_LOWER);
        let size = u64::try_from(length).ok();
        read(
            &format!("counted/arguments/{label}/{HOST_LOWER}/allocated"),
            Measure::Bytes,
            size,
            memory.allocated,
        );
        read(
            &format!("counted/arguments/{label}/{HOST_LOWER}/allocations"),
            Measure::Allocations,
            size,
            memory.allocations,
        );
    }
}

/// The most the bench's process holds while [`WAIT`] makes [`WAITED`] turns, read as `counted/waits/peak`: what its allocator handed out and has not had back since the run's phase began, which holds what stands behind the program's references and nothing of the engine's heap. The loop is compiled before the phase, so what the compiler held is no part of it.
fn counted_waits() {
    let program = compiled_of(&loop_program(&WAIT));
    let profile = recorded(&program, &[WAITED.to_string()], None, &Written::Nowhere);
    let peak = profile
        .peak
        .expect("the bench counts what its process holds");
    read(
        "counted/waits/peak",
        Measure::Bytes,
        Some(WAITED),
        u64::try_from(peak).expect("a peak fits"),
    );
}

/// Every count the measurement reads over the real host, once a group, since a count repeats: a print to a file and to a pipe that takes it whole, a clock's reading, a read of eight bytes from a file, `Proc/args`' answer at two lengths, and the most a loop of waits holds.
fn counted_loops(root: &Path) {
    counted(
        "print_file",
        &PRINT,
        None,
        &Written::Filed(&root.join("output")),
    );
    counted("print_pipe", &PRINT, None, &Written::Piped);
    counted("clock", &CLOCK, None, &Written::Nowhere);
    let input = root.join("input");
    let turns = usize::try_from(COUNTED[1]).expect("a loop's turns fit");
    fs::write(&input, vec![b'a'; 8 * turns]).expect("the input is written");
    counted("read", &READ, Some(&input), &Written::Nowhere);
    counted_arguments();
    counted_waits();
}

/// Measure compilation and execution around the host and guest boundary: the adapter, the rows' requirements and the library's readings of their replies.
///
/// This capture times compilation and execution around the host and guest boundary — [a host operation is a foreign declaration whose types are its whole contract](../../../../documentation/design/runtime/a-host-operation-is-a-foreign-declaration-whose-types-are-its-whole-contract.md): the host's adapter, the rows' requirements and the readings `/std` makes of wire-shaped replies. The cross-language measurement times none of it.
///
/// ## Workloads and reproduction
///
/// `cargo xbench measure host_boundary_measurements` takes it, a group an invocation: an untimed round of each workload, then five rounds, the workloads turned round-robin. Each sample compiles the source afresh against the embedded prelude and executes it once with a fresh scripted host. There is no package-cache lookup. Rust compilation and prelude construction finish before the measurement starts and are excluded. Its figures are `<workload>/compile` and `<workload>/run`, each its span's time, and `<workload>/output`, the bytes the workload wrote.
///
/// - **`monad_io`:** the existing `programs/monad_io.crs` corpus program, with the argument `10000`, requiring stdout `30000\n` and no stderr. It measures the `Io` carrier's per-`bind` cost, which every reading of a reply adds to.
/// - **`stream_copy`:** 2,000 chunks of 256 bytes on standard input, copied to standard output through `Io/read` and `Io/write`, requiring the output to equal the input and no stderr. The scripted host answers `would_block` between chunks, so every chunk costs a read that blocks, a poll, a read that succeeds and a write.
/// - **`tui`:** the bordered listing fixture `coordination.rs` measures beside this file, with the host and assertions the two share: reads, writes, polls and terminal-size queries through a whole session.
/// - **`print_loop`:** 200,000 lines printed, requiring the output they make and no stderr: a host call each, read apart by the call's span and its three parts — the operands read out of the guest, the host's answer and the reply written back — so the crossing inside the engine's closure is the call less its parts, and Wasmtime's entry and trampoline what the run takes beyond `pure_loop`'s and the calls'.
/// - **`pure_loop`:** the same loop with an `Io/pure` where each print was, requiring no output: the guest's own share of `print_loop`.
///
/// A sample's compile and its run are two phases under the recorder: the compile includes parsing, all compiler stages, Binaryen and Cranelift precompilation, and the run deserialization, instantiation and execution. Host setup and output assertions are outside them. A phase is charged its own thread's allocations, and none of Wasmtime's, Binaryen's or Cranelift's threads'.
///
/// These are wall-clock timings under the recorder, with its overhead included.
///
/// ## Over the real host
///
/// Beside those, loops over the real host, each as many turns of one action as its argument says.
///
/// - **`process/<loop>`:** the loop compiled once a group to an executable of its own, as `curios compile` writes one, and run as a process at 100,000 and at 1,100,000 turns, nothing recording it and its output to nothing, a round of it among the workloads' rounds. `process/<loop>/small` and `process/<loop>/large` are the two runs' times around the process, and `process/<loop>/between` the larger less the smaller: what a million turns take, a process's start and end in neither, so its microseconds are a turn's nanoseconds. The loops are `pure`, whose turn crosses nothing; `clock`, a read of the monotonic clock, numbers alone crossing; `empty_write`, a write of no bytes to standard output; and `print`, a line of five bytes.
/// - **`counted/<workload>/<part>`:** what a thousand turns allocate in each part of a host call, `host::lift`, `host::answer` and `host::lower`, as `…/allocated` and `…/allocations`: the loop compiled once and run in the bench's process over the real host, handed its standard streams, a phase at 1,000 and one at 2,000 turns, once a group, and the larger run's counts less the smaller's. The workloads are `print_file` and `print_pipe`, a print to a file and to a pipe that takes it whole; `clock`; and `read`, eight bytes read from a file.
/// - **`counted/arguments/<length>/host::lower`:** what lowering `Proc/args`' answer allocates beside one argument of 1,000 bytes, `short`, and of 100,000, `long`, the program named `loop`: records 00 to 03 named it by the path of its source, under a temporary directory.
/// - **`counted/waits/peak`:** the most the process holds, in what its allocator handed out since the run began, while a loop waits on 100,000 deadlines one after another, each a handle let go of at a collection. The loop is compiled before the run's phase, so the phase compiles nothing: records 00 to 03 read it over the whole of a `curios --profile` process, which loaded the loop's machine code from its package's cabinet.
///
/// A count repeats, in every group; a process's time moves, and is read with its span.
///
/// ## Its records
///
/// `cargo xbench report host_boundary_measurements` reads them: each figure's readings by group, and what each sitting was taken under.
pub fn host_boundary_measurements() {
    let mut monad = || sampled("monad_io", include_str!("../../../programs/monad_io.crs"));
    let mut stream = || sampled("stream_copy", STREAM_COPY);
    let mut tui = || sampled("tui", LISTING_PROGRAM);
    let mut print_loop = || sampled("print_loop", PRINT_LOOP);
    let mut pure_loop = || sampled("pure_loop", PURE_LOOP);
    let root = Temporary::new("host-boundary", "loops");
    fs::create_dir_all(&root).expect("the loops' directory is made");
    counted_loops(&root);
    let [
        mut process_pure,
        mut process_clock,
        mut process_empty_write,
        mut process_print,
    ] = [PURE, CLOCK, EMPTY_WRITE, PRINT].map(|looped| {
        let executable = compiled(&root, &looped);

        move || process_round(looped.name, &executable)
    });
    turn(
        5,
        &mut [
            &mut monad,
            &mut stream,
            &mut tui,
            &mut print_loop,
            &mut pure_loop,
            &mut process_pure,
            &mut process_clock,
            &mut process_empty_write,
            &mut process_print,
        ],
    );
}

/// One sample of `workload`: compiled and run, each a phase, and its compile, its run, each host span inside the run and its output read as its figures, a host call's span by the row it calls as `<workload>/host::call/<row>`.
fn sampled(workload: &str, source: &str) {
    let (host, io) = match workload {
        "monad_io" => MockHost::builder().args(["program", "10000"]).build(),
        "stream_copy" => stream_host(),
        "print_loop" | "pure_loop" => MockHost::builder().build(),
        _ => listing_host(),
    };
    let compiled = phase(TALLIES, || compile(source).expect("workload compiles"));
    compiled.read(&format!("{workload}/compile"), None);
    let ran = phase(TALLIES, || {
        compiled
            .answer
            .run(host, ForeignBindings::empty())
            .expect("workload runs")
    });
    assert_eq!(ran.answer, 0, "the workload answers 0");
    ran.read(&format!("{workload}/run"), None);
    for summary in ran
        .profile
        .summaries
        .iter()
        .filter(|summary| HOST_SPANS.contains(&summary.name))
    {
        let name = match &summary.group {
            Some(row) => format!("{workload}/{}/{row}", summary.name),
            None => format!("{workload}/{}", summary.name),
        };
        read_span(&name, summary, None);
    }
    match workload {
        "monad_io" => {
            assert_eq!(io.output(), b"30000\n", "the workload prints its count");
            assert!(io.errors().is_empty(), "the workload writes no error");
        }
        "stream_copy" => assert_stream(&io),
        "print_loop" => {
            assert_eq!(
                io.output(),
                "line\n".repeat(200_000).as_bytes(),
                "the loop prints each line"
            );
            assert!(io.errors().is_empty(), "the workload writes no error");
        }
        "pure_loop" => {
            assert!(io.output().is_empty(), "the loop prints nothing");
            assert!(io.errors().is_empty(), "the workload writes no error");
        }
        _ => assert_listing(&io),
    }

    read(
        &format!("{workload}/output"),
        Measure::Count,
        None,
        io.output().len() as u64,
    );
}
