//! What `--profile` asks of an invocation: the stream it files, which `curios profile` folds, and the map a sampling profiler names a hosted program's functions by, written only where it is asked; the bytes a stream reads a stage taking as its program grows, which no count the compiler keeps sees; and the prelude's build under a recorder, a measurement `cargo xtask profile prelude` runs.

use {
    curios::{CABINET, TALLIES},
    curios_common::{Style, test_support::*},
    curios_prelude_build::compile,
    curios_profile::{CountingAllocator, Destination, fold_at, trace},
    std::{
        fs,
        path::{Path, PathBuf},
        process::{Command, Output, Stdio},
    },
};

// A program installs the counting allocator, and this binary's measurement reads what it counts.
#[global_allocator]
static ALLOCATOR: CountingAllocator = CountingAllocator;

/// A program a run hosts, which prints one line.
const PROGRAM: &str = "/std/print(\"profiled\\n\")\n";

/// `curios run` over `program` in `root`, with `before` written ahead of the command: what it answered, and where the engine's agent files its process's map.
fn run(root: &Path, program: &str, before: &[&str]) -> (Output, PathBuf) {
    fs::create_dir_all(root).unwrap();
    let written = root.join("program.crs");
    fs::write(&written, program).unwrap();
    let child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(root)
        .args(before)
        .arg("run")
        .arg(&written)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    // The one place the agent files a map, which offers no other: the process's id names it.
    let map = PathBuf::from(format!("/tmp/perf-{}.map", child.id()));

    (child.wait_with_output().unwrap(), map)
}

// A run under `--profile` files its stream where the argument says, and the compiler that filed it folds it: every build carries the recorder.
#[test]
fn a_profiled_run_files_a_stream_its_compiler_folds() {
    let root = Temporary::new("profile", "stream");
    let stream = root.join("stream.pftrace");
    let (output, map) = run(&root, PROGRAM, &["--profile", stream.to_str().unwrap()]);
    let _ = fs::remove_file(&map);
    assert!(output.status.success(), "{output:?}");

    let folded = Command::new(env!("CARGO_BIN_EXE_curios"))
        .arg("profile")
        .arg(&stream)
        .output()
        .unwrap();
    assert!(folded.status.success(), "{folded:?}");
    let summary = String::from_utf8(folded.stdout).unwrap();
    assert!(summary.contains("every span closed"), "{summary}");
    assert!(summary.contains("└─ [trace] "), "{summary}");
}

// The map the engine writes under `--profile` names the guest's emitted functions, which a sampler attributes its samples by.
#[test]
fn a_profiled_run_maps_the_guest_s_functions() {
    let root = Temporary::new("profile", "mapped");
    let stream = root.join("stream.pftrace");
    let (output, map) = run(&root, PROGRAM, &["--profile", stream.to_str().unwrap()]);
    let written = fs::read_to_string(&map);
    let _ = fs::remove_file(&map);
    assert!(output.status.success(), "{output:?}");

    let written = written.unwrap_or_else(|error| panic!("{}: {error}", map.display()));
    assert!(
        written.lines().any(|line| line.contains("func/")),
        "{written}"
    );
}

// A run nobody profiles writes no map: the engine's agent is asked by `--profile` alone.
#[test]
fn a_run_unasked_writes_no_map() {
    let root = Temporary::new("profile", "unmapped");
    let (output, map) = run(&root, PROGRAM, &[]);
    let unasked = map.exists();
    let _ = fs::remove_file(&map);
    assert!(output.status.success(), "{output:?}");

    assert!(!unasked, "{} was written unasked", map.display());
}

/// A program of two witnesses declared in one module, which a diagnostic names alike, by that module, and which reads each, so erasure reaches both.
const WITNESSES: &str = r#"use /std/{Nat, Show};

pub struct One: Type { value: Nat }
pub struct Two: Type { value: Nat }

satisfy Show(One) {
    show(_) => "one",
}
satisfy Show(Two) {
    show(_) => "two",
}

let () = /std/print(Show/show(One { value = 0 }))!;
/std/print(Show/show(Two { value = 0 }))
"#;

// A group is one item, so a fold's costliest group is one declaration and never several summed: the witnesses of one module are each a row of one call, under the elaborator's span, the certifier's and erasure's.
#[test]
fn a_profile_reads_each_witness_of_a_module_as_a_group_of_its_own() {
    let root = Temporary::new("profile", "witnesses");
    let stream = root.join("stream.pftrace");
    let (output, map) = run(&root, WITNESSES, &["--profile", stream.to_str().unwrap()]);
    let _ = fs::remove_file(&map);
    assert!(output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    for span in ["declaration", "certify_declaration", "erase_item"] {
        let witnesses = profile
            .summaries
            .iter()
            .filter(|summary| summary.name == span)
            .filter_map(|summary| Some((summary.group.as_deref()?, summary.calls)))
            .filter(|(group, _)| group.contains("witness"))
            .collect::<Vec<_>>();

        assert_eq!(
            witnesses
                .iter()
                .map(|(_, calls)| *calls)
                .collect::<Vec<_>>(),
            [1, 1],
            "{span} groups the witnesses as {witnesses:?}"
        );
    }
}

/// The bytes the spans named `span` took while the compiler ran `program` under `--profile`, in a directory of the test's `name`: what its allocator counted on their thread while they were entered, summed over their groups.
fn taken(name: &str, program: &str, span: &str) -> u64 {
    let root = Temporary::new("profile", name);
    let stream = root.join("stream.pftrace");
    let (output, map) = run(&root, program, &["--profile", stream.to_str().unwrap()]);
    let _ = fs::remove_file(&map);
    assert!(output.status.success(), "{output:?}");

    fold_at(&stream)
        .unwrap_or_else(|error| panic!("{}: {error}", stream.display()))
        .summaries
        .iter()
        .filter(|summary| summary.name == span)
        .map(|summary| {
            summary
                .memory
                .expect("the compiler counts what it allocates")
                .allocated
        })
        .sum()
}

/// A program whose result stands under `depth` parentheses, each around the next and none a blank apart.
fn nested(depth: usize) -> String {
    format!(
        "/std/print(/std/Nat/to_str({}7{}))\n",
        "(".repeat(depth),
        ")".repeat(depth)
    )
}

// A failure the grammar drops is worded by no one: a keyword tried where a parenthesis stands fails holding the keyword, and what stood in its place is read off the source only where a report asks. Worded where it is raised, each such failure copies the run of parentheses ahead of it, and a nesting twice as deep parses in four times the bytes.
#[test]
fn a_nesting_twice_as_deep_parses_in_about_twice_the_bytes() {
    let [shallow, deep] =
        [500, 1000].map(|depth| taken(&format!("nested-{depth}"), &nested(depth), "run_parser"));

    assert!(
        deep * 2 < shallow * 5,
        "the parse takes {shallow} bytes at 500 levels and {deep} at 1000"
    );
}

/// A program of a family of `constructors` constructors and ten top-level values, each one of them, which reads the last.
fn family(constructors: usize) -> String {
    let declared = (0..constructors)
        .map(|index| format!("| k{index}()\n"))
        .collect::<String>();
    let values = (0..10)
        .map(|index| format!("let v{index}: K = K/k{index}();\n"))
        .collect::<String>();

    format!(
        "induct K: Type\n{declared}end\n\n{values}\n/std/print(match v9 | k0() => \"first\" | _ => \"other\" end)\n"
    )
}

// The functions of a linked form share the names its item declares. A family's item declares each constructor and holds a function for each, and a value that applies one is evaluated in a module the family's item is linked into: a list of those names copied for each function is a square of the family at every value, and a family twice as wide evaluates its values in four times the bytes.
#[test]
fn a_value_of_a_family_twice_as_wide_is_evaluated_in_about_twice_the_bytes() {
    let [narrow, wide] = [100, 200].map(|constructors| {
        taken(
            &format!("family-{constructors}"),
            &family(constructors),
            "evaluate_item",
        )
    });

    assert!(
        wide * 2 < narrow * 5,
        "evaluating ten values takes {narrow} bytes over 100 constructors and {wide} over 200"
    );
}

/// The prelude's build under a recorder: [`compile`] does what `curios-prelude`'s build script does, every root lowered, elaborated, erased and certified, its stream filed at `.artifacts/prelude.pftrace` beside this crate's manifest, and `curios profile`'s answer for it printed, which `curios profile` gives again, with any view, from the stream alone. `cargo xtask profile prelude` runs it.
///
/// **A measurement is asked, and no build is.** A build script takes no argument, so nothing can ask one for a stream, and one that recorded for carrying its instrumentation would record every build; and a program of the build's own crate would put the recorder in the prelude's image key. The images it builds go to a directory of its own, removed when it is done: the ones the compiler embeds are the build script's.
#[test]
#[ignore = "profile: files the prelude's build's stream for `cargo xtask profile prelude` to read, and no record"]
fn prelude_build_profile() {
    let stream = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join(".artifacts")
        .join("prelude.pftrace");
    let out = Temporary::new("profile", "prelude");
    fs::create_dir_all(&out).unwrap();

    trace(Destination::File(stream.clone()), TALLIES, || {
        compile(&out);
    })
    .unwrap_or_else(|error| panic!("{}: {error}", stream.display()));

    print!(
        "{}",
        fold_at(&stream)
            .unwrap_or_else(|error| panic!("{}: {error}", stream.display()))
            .answer(&stream, &Style::plain())
    );
}
