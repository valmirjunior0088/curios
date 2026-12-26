//! End-to-end tests of the `compile` subcommand's bundler: compile a package's program to a native executable, run it, and check what it produced.
//!
//! Those that exec what they produced run with the ordinary suite all the same: the compiler embeds its launcher, so the produced executable is self-contained, and a build of this crate already has the launcher it embeds.

use {
    curios::CABINET,
    curios_common::{digest, fill, test_support::*},
    curios_wasm::{
        AddressType, CompType, Export, Expr, Func, FuncName, FuncType, Instr, Limits, LocalName,
        MemName, MemType, Module, Names, NumType, ResultType, SubType, TypeName, ValType, to_bytes,
    },
    std::{
        fs,
        io::{Read, Write},
        os::unix,
        path::Path,
        process::{Command, Stdio},
    },
};

/// `i32`, the carrier the allocator's size and offset cross as.
fn i32_type() -> ValType {
    ValType::Num(NumType::I32)
}

/// `i64`, the carrier a `Nat` crosses to a plugin as.
fn i64_type() -> ValType {
    ValType::Num(NumType::I64)
}

/// One export: its name, its signature, and its whole body.
fn export(
    module: &mut Module,
    name: &str,
    inputs: Vec<ValType>,
    outputs: Vec<ValType>,
    body: Vec<Instr>,
) {
    let type_name = TypeName::from(name);
    let func_name = FuncName::from(name);

    module.add_type(
        type_name.clone(),
        SubType {
            is_final: true,
            super_types: vec![],
            comp_type: CompType::Func(FuncType {
                inputs: ResultType::from(inputs.clone()),
                outputs: ResultType::from(outputs),
            }),
        },
    );
    module.add_func(
        func_name.clone(),
        Func {
            type_name,
            params: (0..inputs.len())
                .map(|index| LocalName::from(format!("a{index}")))
                .collect(),
            locals: vec![],
            expr: Expr::from(body),
        },
    );
    module.add_export(name, Export::Func(func_name));
}

/// The fixture plugin: the memory and allocator conformance demands, and one function to answer a declaration with.
///
/// `alloc` answers a constant offset. Nothing here crosses a byte string, so there is nothing to allocate for — the export exists because a plugin is refused without one, and a bump allocator would only be a fixture that could run out.
fn plugin() -> Vec<u8> {
    let mut module = Module::new("probe");

    let memory = MemName::from("memory");
    module.add_memory(
        memory.clone(),
        MemType {
            address_type: AddressType::I32,
            limits: Limits { min: 1, max: None },
        },
    );
    module.add_export("memory", Export::Memory(memory));

    export(
        &mut module,
        "alloc",
        vec![i32_type()],
        vec![i32_type()],
        vec![Instr::I32Const { value: 0 }],
    );

    // Doubled, so the answer could not be the argument passed through.
    export(
        &mut module,
        "double",
        vec![i64_type()],
        vec![i64_type()],
        vec![
            Instr::LocalGet {
                local_name: LocalName::from("a0"),
            },
            Instr::I64Const { value: 2 },
            Instr::I64Mul,
        ],
    );

    // A trap, for a module that fails while it answers.
    export(
        &mut module,
        "trapping",
        vec![i64_type()],
        vec![i64_type()],
        vec![Instr::Unreachable],
    );

    // A word where a `Nat` is declared: an `i32`, which no `Nat` crosses to a module as.
    export(
        &mut module,
        "truthy",
        vec![],
        vec![i32_type()],
        vec![Instr::I32Const { value: 1 }],
    );

    to_bytes(&module, Names::Written).expect("the module keeps to its engines' limits")
}

/// A package `name` under `root` whose library declares `pub foreign double(Nat) -> Nat;`, whose program calls it, and whose manifest names the fixture plugin in each of `rows`, a row's name beside the export it says answers `double`.
fn calling_double(root: &Path, name: &str, rows: &[(&str, &str)]) -> std::path::PathBuf {
    let package = root.join(name);
    fs::create_dir_all(&package).expect("create the temp package");

    let wasm = plugin();
    fs::write(package.join("plugin.wasm"), &wasm).expect("write the plugin");

    // Each row pins the module by the digest of the bytes just written, which is what a `path` delivery is accepted against.
    let rows = rows
        .iter()
        .map(|(row, export)| {
            format!(
                "\n[foreign.{row}.native]\npath = \"plugin.wasm\"\nhash = \"f1:{}\"\n\n[foreign.{row}.answers]\ndouble = \"{export}\"\n",
                digest(&wasm)
            )
        })
        .collect::<String>();
    fs::write(
        package.join("curios.toml"),
        format!(
            "compiler = \"{compiler}\"\nname = \"{name}\"\n{rows}",
            compiler = env!("CARGO_PKG_VERSION")
        ),
    )
    .expect("write the manifest");

    fs::write(package.join("lib.crs"), "pub foreign double(Nat) -> Nat;\n")
        .expect("write the library");
    fs::write(
        package.join("exe.crs"),
        fill!("let main() -> /std/Io({}) => let doubled = /${name}/double(3)!;\nlet _ = /std/Proc/exit(@{}, /std/Byte/low(doubled))!;\n/std/Io/pure(());\nmain()\n", name),
    )
    .expect("write the temp source");

    package
}

/// What `compile` says where it refuses to write `output`, run in `directory` with `arguments` after the destination; nothing is written.
fn refused(directory: &Path, output: &Path, arguments: &[&str]) -> String {
    let compiled = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .arg("compile")
        .arg("-o")
        .arg(output)
        .args(arguments)
        .current_dir(directory)
        .output()
        .expect("run the compiler");

    assert!(
        !compiled.status.success(),
        "an executable its launcher would refuse was written"
    );
    assert!(
        !output.exists(),
        "a refused compile left an executable behind"
    );

    String::from_utf8_lossy(&compiled.stderr).into_owned()
}

/// A program that calls a `foreign` of its own, which no `[foreign]` row answers, and declares a test that calls it too.
const UNANSWERED: &str = "foreign frobnicate(Nat) -> Nat;\nlet main() -> /std/Io({}) => let n = frobnicate(3)!;\n/std/print(/std/Nat/to_str(n));\ntest frobbed => let n = frobnicate(3)!;\n/std/Test/equal(n, 6);\nmain()\n";

/// `compile` links what it bundles before it writes, as `run` links before it runs: a reached row nothing answers is refused by its name and by what would answer it, a `[foreign]` row, and no executable is written that its launcher would refuse at every start.
#[test]
fn compile_refuses_a_row_nothing_answers_and_says_what_would() {
    let root = Temporary::new("cli-bundle", "unanswered");
    let package = root.join("unanswered");
    fs::create_dir_all(&package).expect("create the temp package");
    fs::write(
        package.join("curios.toml"),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"unanswered\"\n"
        ),
    )
    .expect("write the manifest");
    fs::write(package.join("exe.crs"), UNANSWERED).expect("write the temp source");

    let refusal = refused(&package, &root.join("unanswered.out"), &[]);

    assert!(
        refusal.contains(
            "no implementation\n│  `/frobnicate` is declared `foreign`\n│  no `[foreign]` row of the package's manifests names an export that answers it"
        ),
        "{refusal}"
    );
}

/// A member of an umbrella links the rows of its own manifest, as a package standing alone does: the graph walked for them is the one of the package that declares the program, and the umbrella's directory, where `.curios/` sits, declares no package to walk from.
#[test]
fn an_umbrella_members_program_links_its_own_foreign_rows() {
    let root = Temporary::new("cli-bundle", "member");
    let package = calling_double(&root, "ffi", &[("probe", "double")]);
    fs::write(
        root.join("curios.toml"),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nmembers = [\"ffi\"]\n"
        ),
    )
    .expect("write the umbrella");

    // A member inherits its umbrella's `compiler`, and is refused for stating one of its own.
    let manifest = package.join("curios.toml");
    let stated = fs::read_to_string(&manifest).expect("read the member's manifest");
    fs::write(
        &manifest,
        stated.replace(
            concat!("compiler = \"", env!("CARGO_PKG_VERSION"), "\"\n"),
            "",
        ),
    )
    .expect("write the member's manifest");

    let run = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .arg("run")
        .current_dir(&package)
        .output()
        .expect("run the compiler");

    assert_eq!(
        run.status.code(),
        Some(6),
        "the member's plugin did not answer: {}",
        String::from_utf8_lossy(&run.stderr)
    );
}

/// A row that states only a `browser` table is its author's word that the native target links nothing for it: a program reaching one of its declarations is refused natively, naming the row, the table it lacks, and the stand-in for its gateway that table would hold, before anything is written.
#[test]
fn a_row_with_no_native_table_is_refused_natively_by_name() {
    let root = Temporary::new("cli-bundle", "browser-only");
    let package = root.join("clock");
    fs::create_dir_all(package.join("web")).expect("create the temp package");

    let gateway = b"export const double = (n) => n * 2n;\n";
    fs::write(package.join("web/double.js"), gateway).expect("write the gateway");
    fs::write(
        package.join("curios.toml"),
        format!(
            "compiler = \"{compiler}\"\nname = \"clock\"\n\n[foreign.page.browser]\npath = \"web/double.js\"\nhash = \"f1:{}\"\n\n[foreign.page.answers]\ndouble = \"double\"\n",
            digest(gateway), compiler = env!("CARGO_PKG_VERSION")),
    )
    .expect("write the manifest");
    fs::write(package.join("lib.crs"), "pub foreign double(Nat) -> Nat;\n")
        .expect("write the library");
    fs::write(
        package.join("exe.crs"),
        "let main() -> /std/Io({}) => let doubled = /clock/double(3)!;\n/std/print(/std/Nat/to_str(doubled));\nmain()\n",
    )
    .expect("write the temp source");

    let refusal = refused(&package, &root.join("clock.out"), &[]);

    assert!(
        refusal.contains(
            "`/clock/double` is answered by the foreign row `page` of `/clock`\n│  that row states no `[foreign.page.native]`\n│  the native target has nothing to link for it\n│  a `.wasm` standing in for its gateway, stated as `[foreign.page.native]`, is what `run` and `test` link\n│  `test --target browser` runs its tests against the gateway"
        ),
        "{refusal}"
    );
}

/// A loose program has no manifest to write a `[foreign]` row in, and `compile`, `run` and `test` each say so of a row of its own, where the link would say only that nothing answered — `test` once, before any test runs, as the other two do before a step.
#[test]
fn a_loose_program_is_told_it_has_no_manifest_to_answer_its_foreign_in() {
    let root = Temporary::new("cli-bundle", "loose");
    fs::create_dir_all(&*root).expect("create the temp directory");
    fs::write(root.join("loose.crs"), UNANSWERED).expect("write the temp source");

    let expected = "no implementation\n│  `/frobnicate` is declared `foreign`\n│  a `foreign` is answered by a module that a `[foreign]` row of a manifest names\n│  a loose program has no manifest to write one in";

    let refusal = refused(&root, &root.join("loose.out"), &["loose.crs"]);
    assert!(refusal.contains(expected), "{refusal}");

    let mut run = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .args(["run", "-"])
        .current_dir(&*root)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("run the compiler");
    run.stdin
        .take()
        .expect("standard input is piped")
        .write_all(UNANSWERED.as_bytes())
        .expect("the program is written");
    let run = run.wait_with_output().expect("the compiler exits");

    assert_eq!(run.status.code(), Some(1));
    assert!(
        String::from_utf8_lossy(&run.stderr).contains(expected),
        "{}",
        String::from_utf8_lossy(&run.stderr)
    );

    let tested = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .args(["test", "loose.crs"])
        .current_dir(&*root)
        .output()
        .expect("run the compiler");
    let said = String::from_utf8_lossy(&tested.stderr);

    assert_eq!(tested.status.code(), Some(1), "{said}");
    assert!(said.contains(expected), "{said}");
    assert!(!said.contains("frobbed"), "a test ran: {said}");
}

/// What a run refuses of a package's modules is refused by `compile` too: two rows that claim one declaration, where the manifest is read, and an export that answers another type than its declaration crosses as, where the two are linked.
#[test]
fn compile_refuses_the_modules_a_run_would() {
    let root = Temporary::new("cli-bundle", "refused");

    let twice = calling_double(&root, "twice", &[("one", "double"), ("two", "double")]);
    let refusal = refused(&twice, &root.join("twice.out"), &[]);
    assert!(
        refusal.contains("`one` and `two` both name an export that answers `/twice/double`"),
        "{refusal}"
    );

    let mistyped = calling_double(&root, "mistyped", &[("probe", "truthy")]);
    let refusal = refused(&mistyped, &root.join("mistyped.out"), &[]);
    assert!(
        refusal.contains("the module `probe` of `/mistyped` exports `truthy` to answer `/mistyped/double`\n│  obtained: () -> (i32)\n│  expected: (i64) -> (i64)"),
        "{refusal}"
    );
}

/// A claim is held to a declaration however the program is reached: a run that reuses the payload an earlier run filed compiles no unit, so the claims a manifest has gained since are held by what the stored units record. Without that, a claim on no declaration is admitted for as long as the cabinet answers and refused the moment it is emptied.
#[test]
fn a_claim_written_after_a_run_is_refused_by_the_next() {
    let root = Temporary::new("cli-bundle", "claimed");
    let package = calling_double(&root, "claimed", &[("probe", "double")]);
    let run = || {
        Command::new(env!("CARGO_BIN_EXE_curios"))
            .env_remove(CABINET)
            .arg("run")
            .current_dir(&package)
            .output()
            .expect("run the compiler")
    };

    assert_eq!(run().status.code(), Some(6), "the module answers");
    assert_eq!(
        run().status.code(),
        Some(6),
        "and answers again from the cabinet"
    );

    let manifest = package.join("curios.toml");
    let claiming = format!(
        "{}nowhere = \"double\"\n",
        fs::read_to_string(&manifest).expect("read the manifest")
    );
    fs::write(&manifest, claiming).expect("write the manifest");

    let refused = run();
    assert_eq!(refused.status.code(), Some(1));
    assert!(
        String::from_utf8_lossy(&refused.stderr).contains(
            "the foreign row `probe` says an export answers `/claimed/nowhere`\n│  `/claimed` declares no such `foreign`"
        ),
        "{}",
        String::from_utf8_lossy(&refused.stderr)
    );
}

/// Compile the package at `package` to `output`, failing the test if the compiler refuses.
fn compile(package: &Path, output: &Path) {
    let compiled = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .arg("compile")
        .arg("-o")
        .arg(output)
        .current_dir(package)
        .output()
        .expect("run the compiler");

    assert!(
        compiled.status.success(),
        "compile failed: {}",
        String::from_utf8_lossy(&compiled.stderr)
    );
}

#[test]
fn compile_produces_a_runnable_executable() {
    // `compile` builds a declared executable, so the program is a package: a one-line manifest beside its `exe.crs`, and the executable beside the package — both in a directory of their own that goes away with the test.
    let root = Temporary::new("cli-bundle", "e2e");
    let package = root.join("bundle");
    let output = root.join("bundle.out");
    fs::create_dir_all(&package).expect("create the temp package");
    fs::write(
        package.join("curios.toml"),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"bundle\"\n"
        ),
    )
    .expect("write the manifest");
    fs::write(package.join("exe.crs"), r#"/std/print("hello")"#).expect("write the temp source");

    compile(&package, &output);

    let run = Command::new(&output).output().expect("exec the bundle");
    assert!(
        run.status.success(),
        "bundle exited with failure: {:?}",
        run.status
    );
    assert_eq!(String::from_utf8_lossy(&run.stdout), "hello");
}

/// A program that writes a line and then a second on the other stream: to standard output first with no argument, and to standard error first with one.
fn printer(root: &Path) -> std::path::PathBuf {
    let package = root.join("printer");
    let output = root.join("printer.out");
    fs::create_dir_all(&package).expect("create the temp package");
    fs::write(
        package.join("curios.toml"),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"printer\"\n"
        ),
    )
    .expect("write the manifest");
    fs::write(
        package.join("exe.crs"),
        r#"use /std/{List, print, print_err}
let entry() -> /std/Io({}) =>
    let arguments = /std/Proc/args()!;
    match List/first(arguments)
    | some(_) =>
        let _ = print_err("written\n")!;
        print("after\n")
    | none() =>
        let _ = print("written\n")!;
        print_err("after\n")
    end;
entry()
"#,
    )
    .expect("write the temp source");

    compile(&package, &output);

    output
}

/// The writing end of a pipe whose reading end is already closed.
fn deaf_pipe() -> std::io::PipeWriter {
    let (reader, writer) = std::io::pipe().expect("open a pipe");
    drop(reader);
    writer
}

/// An executable asked to end by a terminating signal runs the releases of every scope still open and then ends by that signal, as `run` ends the program.
#[test]
fn a_terminating_signal_runs_an_executables_releases_and_then_ends_it() {
    let root = Temporary::new("cli-bundle", "signalled");
    let package = root.join("waiter");
    let output = root.join("waiter.out");
    fs::create_dir_all(&package).expect("create the temp package");
    fs::write(
        package.join("curios.toml"),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"waiter\"\n"
        ),
    )
    .expect("write the manifest");
    fs::write(
        package.join("exe.crs"),
        r#"use /std/{Io, print}
use /std/time/{Duration}
let entry() -> Io({}) =>
    Io/scope((s) =>
        let () = Io/Scope/defer(s, (_) => print("released"))!;
        let () = print("ready|")!;
        Io/sleep(Duration/of_secs(60)));
entry()
"#,
    )
    .expect("write the temp source");
    compile(&package, &output);

    let mut run = Command::new(&output)
        .stdout(Stdio::piped())
        .spawn()
        .expect("exec the bundle");
    let mut stdout = run.stdout.take().expect("standard output is piped");
    let mut ready = [0; 6];
    stdout
        .read_exact(&mut ready)
        .expect("the program says it is ready");
    let sent = Command::new("kill")
        .args(["-TERM", &run.id().to_string()])
        .status()
        .expect("the signal is sent");
    let mut after = String::new();
    stdout
        .read_to_string(&mut after)
        .expect("the program writes to its end");
    let status = run.wait().expect("the bundle ends");

    assert!(sent.success(), "{sent:?}");
    assert_eq!((&ready, after.as_str()), (b"ready|", "released"));
    assert_eq!(
        unix::process::ExitStatusExt::signal(&status),
        Some(15),
        "{status:?}"
    );
}

/// A `print` whose reader has gone ends the program with 141, the status a shell reports for a process `SIGPIPE` ended, and says nothing.
#[test]
fn a_print_whose_reader_has_gone_ends_the_program_with_141_and_says_nothing() {
    let root = Temporary::new("cli-bundle", "print-reader-gone");
    let printer = printer(&root);

    let run = Command::new(&printer)
        .stdout(deaf_pipe())
        .output()
        .expect("exec the bundle");

    assert_eq!(run.status.code(), Some(141), "{run:?}");
    assert_eq!(String::from_utf8_lossy(&run.stderr), "");
}

/// A `print` that cannot write for any other reason ends the program with 1 once standard error says which stream failed and why: here a standard output open only for reading, which both release targets refuse with `EBADF`.
#[test]
fn a_print_that_cannot_write_ends_the_program_with_1_and_says_why() {
    let root = Temporary::new("cli-bundle", "print-refused");
    let printer = printer(&root);
    let file = root.join("read-only");
    fs::write(&file, "").expect("write the file standard output reads");

    let run = Command::new(&printer)
        .stdout(fs::File::open(&file).expect("open the file for reading"))
        .output()
        .expect("exec the bundle");

    assert_eq!(run.status.code(), Some(1), "{run:?}");
    assert_eq!(
        String::from_utf8_lossy(&run.stderr),
        "standard output could not be written: other(9)\n"
    );
}

/// A `print_err` whose reader has gone ends the program as `print`'s does, before the line it would have printed next.
#[test]
fn a_print_err_whose_reader_has_gone_ends_the_program_with_141() {
    let root = Temporary::new("cli-bundle", "print-err-reader-gone");
    let printer = printer(&root);

    let run = Command::new(&printer)
        .arg("stderr first")
        .stderr(deaf_pipe())
        .output()
        .expect("exec the bundle");

    assert_eq!(run.status.code(), Some(141), "{run:?}");
    assert_eq!(String::from_utf8_lossy(&run.stdout), "");
}

/// A branch reading standard input waits alone: the other branch ticks meanwhile, and the input is written only once a tick has been read off the output, so the read can end only where the ticker ran while it waited. Input written anyway after a bound ends a run whose read held the whole program, which then answers with no tick before it.
#[test]
fn a_branch_ticks_while_another_reads_standard_input() {
    let root = Temporary::new("cli-bundle", "stdin-ticker");
    let package = root.join("ticker");
    let output = root.join("ticker.out");
    fs::create_dir_all(&package).expect("create the temp package");
    fs::write(
        package.join("curios.toml"),
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"ticker\"\n"
        ),
    )
    .expect("write the manifest");
    fs::write(
        package.join("exe.crs"),
        r#"use /std/{Io, Nat, Str, Bytes, Proc}
use /std/Io/{Try}
use /std/time/{Duration}
let ticks(n: Nat) -> Io({}) =>
    match n
    | 0 => Io/pure(())
    | m + 1 =>
        let _ = Io/sleep(Duration/of_millis(10))!;
        let _ = /std/print("tick\n")!;
        ticks(m)
    end;
let reading() -> Io({}) =>
    let input = Io/Reader/new(Proc/stdin)!;
    let read = Try/run(Io/Reader/rest(input))!;
    match read
    | success(bytes) => /std/print(Str/concat("read ", Nat/to_str(Bytes/length(bytes))))
    | failure(_) => /std/print("failed")
    end;
Io/select([reading(), ticks(3000)])
"#,
    )
    .expect("write the temp source");

    compile(&package, &output);

    let mut run = Command::new(&output)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .expect("exec the bundle");
    let mut input = run.stdin.take().expect("the input was piped");
    let mut ticked = run.stdout.take().expect("the output was piped");

    let (tick, ticking) = std::sync::mpsc::channel::<()>();
    let writer = std::thread::spawn(move || {
        let _ = ticking.recv_timeout(std::time::Duration::from_secs(20));
        input
            .write_all(b"line\n")
            .expect("the bundle takes its input");
    });

    let mut seen = Vec::new();
    let mut byte = [0];
    while std::io::Read::read(&mut ticked, &mut byte).expect("the output reads") == 1 {
        seen.push(byte[0]);
        if seen.ends_with(b"tick\n") {
            let _ = tick.send(());
        }
    }
    writer.join().expect("the writer ends");

    assert!(run.wait().expect("the bundle ends").success());
    let seen = String::from_utf8_lossy(&seen);
    assert!(
        seen.starts_with("tick\n") && seen.ends_with("read 5"),
        "a tick before the read's answer: {seen:?}"
    );
}

/// A program keeps the modules answering its `foreign` declarations when it leaves the machine that built it.
///
/// **This is what the bundle format is for.** `curios run` links a plugin by reading the manifest, hashing the `.wasm` beside it and compiling it; none of those three things exist where a compiled executable runs. So the module is precompiled into the tail and the launcher deserializes it — and the executable is run from a directory holding nothing else, which is the only way to show that no part of the package was still being reached.
#[test]
fn a_compiled_executable_carries_the_modules_answering_its_foreign_declarations() {
    let root = Temporary::new("cli-bundle", "ffi");
    let package = calling_double(&root, "ffi", &[("probe", "double")]);

    // Somewhere else entirely, holding nothing but the executable: no manifest to read a row from, no `.wasm` to hash, no cabinet to look in.
    let elsewhere = root.join("elsewhere");
    fs::create_dir_all(&elsewhere).expect("create the run directory");
    let output = elsewhere.join("ffi.out");

    compile(&package, &output);

    let run = Command::new(&output)
        .current_dir(&elsewhere)
        .output()
        .expect("exec the bundle");

    assert_eq!(
        run.status.code(),
        Some(6),
        "the bundled plugin did not answer: {}",
        String::from_utf8_lossy(&run.stderr)
    );
}

/// A module that traps while it answers ends the program, naming the module and the export it failed in, as `curios run` does.
#[test]
fn a_module_that_traps_is_named_with_the_export_it_failed_in() {
    let root = Temporary::new("cli-bundle", "trapped");
    let package = calling_double(&root, "trapped", &[("probe", "trapping")]);
    let output = root.join("trapped.out");

    compile(&package, &output);

    let run = Command::new(&output).output().expect("exec the bundle");
    let said = String::from_utf8_lossy(&run.stderr);

    assert_eq!(run.status.code(), Some(1), "{said}");
    assert!(
        said.starts_with("module failure: the module `probe` of `/trapped` failed in `trapping`: "),
        "{said}"
    );
}

/// A byte of the program's machine code damaged after `compile` wrote it is refused before anything runs. Past a payload's header nothing else reads machine code, so the damaged byte would run as code nobody compiled.
#[test]
fn a_payload_damaged_after_it_was_written_is_refused_before_it_runs() {
    let root = Temporary::new("cli-bundle", "damaged");
    let output = printer(&root);

    let mut image = fs::read(&output).expect("read the executable");
    // The program's payload is the last object in the image, since a program reaching no `foreign` carries no module but its own.
    let payload = image
        .windows(4)
        .rposition(|window| window == b"\x7fELF")
        .expect("the engine writes machine code as an ELF object");
    let damaged = payload + (image.len() - payload) / 2;
    image[damaged] ^= 0xff;
    fs::write(&output, image).expect("write the damaged executable");

    let run = Command::new(&output).output().expect("exec the bundle");

    assert_eq!(
        String::from_utf8_lossy(&run.stderr),
        "corrupt bundle: this executable's payload is not what it was written with\n"
    );
    assert_eq!(run.status.code(), Some(1));
    assert!(run.stdout.is_empty(), "the damaged program ran");
}
