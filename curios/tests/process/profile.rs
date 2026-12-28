//! What `--profile` asks of an invocation: the stream it files, and the map a sampling profiler names a hosted program's functions by, written only where it is asked; the bytes a stream reads a stage taking as its program grows, which no count the compiler keeps sees; and the judgments `--judgments` writes into the stream, read back each beneath the judgment that asked it.

use {
    curios::CABINET,
    curios_cert::CERTIFY_DECLARATION,
    curios_common::test_support::*,
    curios_core::Hearing,
    curios_elab::DECLARATION,
    curios_erase::{ERASE_ITEM, EVALUATE_ITEM},
    curios_parse::RUN_PARSER,
    curios_pipeline::LOWER_FROM_ANF,
    curios_profile::test_support::*,
    curios_tracing::{OUTCOME, Outcome, QUESTION},
    std::{
        collections::BTreeSet,
        fs,
        io::Write,
        os::unix,
        path::{Path, PathBuf},
        process::{Command, Output, Stdio},
    },
};

/// What a judgment concluded, by the name a reader of the stream reads each outcome by.
const HOLDS: &str = Outcome::Holds.name();
const MISMATCH: &str = Outcome::Mismatch.name();
const BLOCKED: &str = Outcome::Blocked.name();
const FAILED: &str = Outcome::Failed.name();
const REDUCED: &str = Outcome::Reduced.name();

/// A program a run hosts, which prints one line.
const PROGRAM: &str = "/std/print(\"profiled\\n\")\n";

/// `curios run` over `program` in `root`, with `before` written ahead of the command: what it answered, and where the engine's agent files its process's map.
fn run(root: &Path, program: &str, before: &[&str]) -> (Output, PathBuf) {
    fs::create_dir_all(root).expect("the test's directory is made");
    let written = root.join("program.crs");
    fs::write(&written, program).expect("the test's file is written");
    let child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(root)
        .args(before)
        .arg("run")
        .arg(&written)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("the command starts");
    // The one place the agent files a map, which offers no other: the process's id names it.
    let map = PathBuf::from(format!("/tmp/perf-{}.map", child.id()));

    (
        child.wait_with_output().expect("the command is waited on"),
        map,
    )
}

/// The stream filed at `stream`, read back.
fn read(stream: &Path) -> Timeline {
    decoded_at(stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()))
}

// A run under `--profile` files its stream where the argument says, holding the stages it ran with every span closed: every build carries the recorder.
#[test]
fn a_profiled_run_files_a_stream_whose_every_span_closed() {
    let root = Temporary::new("profile", "stream");
    let stream = root.join("stream.pftrace");
    let (output, map) = run(&root, PROGRAM, &["--profile", stream.to_str().unwrap()]);
    let _ = fs::remove_file(&map);
    assert!(output.status.success(), "{output:?}");

    let timeline = read(&stream);
    let open = timeline.open().collect::<Vec<_>>();
    assert!(open.is_empty(), "{open:#?}");
    assert!(
        timeline.named(RUN_PARSER).next().is_some(),
        "the parser's span is in the stream"
    );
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
const WITNESSES: &str = r#"use /std/{Nat, Show}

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

// A group is one item, so a query's costliest group is one declaration and never several summed: the witnesses of one module are each a group, under the elaborator's span, the certifier's and erasure's, however many attempts at it either checker made.
#[test]
fn a_profile_reads_each_witness_of_a_module_as_a_group_of_its_own() {
    let root = Temporary::new("profile", "witnesses");
    let stream = root.join("stream.pftrace");
    let (output, map) = run(&root, WITNESSES, &["--profile", stream.to_str().unwrap()]);
    let _ = fs::remove_file(&map);
    assert!(output.status.success(), "{output:?}");

    let timeline = read(&stream);
    for span in [DECLARATION, CERTIFY_DECLARATION, ERASE_ITEM] {
        let witnesses = timeline
            .named(span)
            .filter_map(|slice| slice.field("group"))
            .filter(|group| group.contains("witness"))
            .collect::<BTreeSet<_>>();

        assert_eq!(
            witnesses.len(),
            2,
            "{span} groups the witnesses as {witnesses:?}"
        );
    }
}

/// The bytes the spans named `span` took while the compiler ran `program` under `--profile`, in a directory of the test's `name`: what its allocator counted on their thread while they were entered, summed over their groups.
fn taken(name: &str, program: &str, span: &str) -> u64 {
    let root = Temporary::new("profile", name);
    let stream = root.join("stream.pftrace");
    let (output, map) = run(
        &root,
        program,
        &["--profile", stream.to_str().expect("the path is UTF-8")],
    );
    let _ = fs::remove_file(&map);
    assert!(output.status.success(), "{output:?}");

    read(&stream)
        .named(span)
        .map(|slice| {
            slice
                .allocated()
                .expect("the compiler counts what it allocates")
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
        [500, 1000].map(|depth| taken(&format!("nested-{depth}"), &nested(depth), RUN_PARSER));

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
        .map(|index| format!("def v{index}: K = K/k{index}();\n"))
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
            EVALUATE_ITEM,
        )
    });

    assert!(
        wide * 2 < narrow * 5,
        "evaluating ten values takes {narrow} bytes over 100 constructors and {wide} over 200"
    );
}

/// A value held to a type it names through another declaration: each checker asks whether the value's type may stand where the one named is wanted.
const JUDGED: &str = "pub def Count: Type = /std/Nat;\npub def three: Count = 3;\n";

/// `curios wonder --stage` at `rung` over `program` on standard input in `root`, under `--profile` filed at `stream`: what it answered.
fn staged(root: &Path, stream: &Path, rung: &str, program: &str) -> Output {
    fs::create_dir_all(root).expect("the test's directory is made");
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(root)
        .arg("--profile")
        .arg(stream)
        .args(["wonder", "--stage", rung, "-"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("the command starts");
    child
        .stdin
        .take()
        .expect("the command's stream is piped")
        .write_all(program.as_bytes())
        .expect("the program is written to the command");

    child.wait_with_output().expect("the command is waited on")
}

// A rung before the back half is reached by the check, which stops where the verdicts stop: `core-elab` lowers nothing from ANF, where `anf`, which the back half opens with, does.
#[test]
fn a_rung_before_the_back_half_is_answered_without_it() {
    for (rung, lowered) in [("core-elab", 0), ("anf", 1)] {
        let root = Temporary::new("profile", &format!("stage-{rung}"));
        let stream = root.join("stream.pftrace");
        let output = staged(&root, &stream, rung, PROGRAM);
        assert!(output.status.success(), "{output:?}");

        assert_eq!(
            read(&stream).named(LOWER_FROM_ANF).count(),
            lowered,
            "{rung}"
        );
    }
}

/// A path a flag names to be written is refused where a Curios source stands, one the command reads or another, by its own name or through a link, and the source is as it was. A path that names no source is written.
#[test]
fn no_command_writes_over_a_curios_source() {
    let root = Temporary::new("profile", "sources");
    fs::create_dir_all(&root).expect("the test's directory is made");
    for name in ["app.crs", "other.crs", "proof.crsc"] {
        fs::write(root.join(name), PROGRAM).expect("the test's file is written");
    }
    unix::fs::symlink("other.crs", root.join("linked")).expect("the test's link is made");
    let curios = |arguments: &[&str]| {
        Command::new(env!("CARGO_BIN_EXE_curios"))
            .env_remove(CABINET)
            .current_dir(&root)
            .args(arguments)
            .output()
            .expect("the command runs")
    };

    for arguments in [
        // The path of the recording left out, so the subject is taken for it.
        &["check", "--profile", "app.crs"][..],
        &["--profile", "other.crs", "check", "app.crs"],
        &["--profile", "proof.crsc", "check", "app.crs"],
        &["--profile", "linked", "check", "app.crs"],
        &["check", "--judgments", "/main", "app.crs", "app.crs"],
        &["compile", "app.crs", "--output", "other.crs"],
        &["compile", "app.crs", "--output", "linked"],
    ] {
        let output = curios(arguments);
        let said = String::from_utf8_lossy(&output.stderr);
        assert!(!output.status.success(), "{arguments:?}: {said}");
        assert!(
            said.contains("output over a source"),
            "{arguments:?}: {said}"
        );
        for name in ["app.crs", "other.crs", "proof.crsc"] {
            let held = fs::read_to_string(root.join(name)).expect("the source stands");
            assert_eq!(held, PROGRAM, "{arguments:?}: {name}");
        }
    }

    let output = curios(&["--profile", "stream.pftrace", "check", "app.crs"]);
    assert!(output.status.success(), "{output:?}");
    assert!(root.join("stream.pftrace").is_file());
}

/// `curios check` over `program` on standard input in `root`, filing the judgments of `asked` at `stream`: what it answered.
fn judged(root: &Path, stream: &Path, asked: &str, program: &str) -> Output {
    fs::create_dir_all(root).expect("the test's directory is made");
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(root)
        .arg("check")
        .args(["--judgments", asked])
        .arg(stream)
        .arg("-")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("the command starts");
    child
        .stdin
        .take()
        .expect("the command's stream is piped")
        .write_all(program.as_bytes())
        .expect("the program is written to the command");

    child.wait_with_output().expect("the command is waited on")
}

// The judgments both checkers make in the declaration asked are read back from the stream, and nothing else: each holds the value to the type it names by one subsumption, which the certifier decides by a conversion asked inside it.
#[test]
fn the_judgments_both_checkers_make_in_the_declaration_asked_read_back_as_trees() {
    let root = Temporary::new("profile", "judgments");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/three", JUDGED);
    assert!(output.status.success(), "{output:?}");

    let timeline = read(&stream);
    assert_eq!(
        judgments(&timeline).count(),
        timeline.slices.len(),
        "{:#?}",
        timeline.slices
    );
    let question = "#NatType ≤ /Count";
    let asked_by = |checker: &str| {
        judgments(&timeline)
            .filter(|&at| timeline.slices[at].target.starts_with(checker))
            .find(|&at| ruled(&timeline, at).1 == question)
            .unwrap_or_else(|| {
                panic!(
                    "{checker} asked no `{question}` in {:#?}",
                    listed(&timeline)
                )
            })
    };
    let (elaborated, certified) = (asked_by("curios_elab"), asked_by("curios_cert"));
    for judged in [elaborated, certified] {
        assert_eq!(
            ruled(&timeline, judged),
            (Hearing::SUBSUMPTION, question, Some(HOLDS))
        );
    }
    assert_eq!(
        asked(&timeline, certified)
            .into_iter()
            .map(|asked| ruled(&timeline, asked))
            .collect::<Vec<_>>(),
        [(Hearing::CONVERSION, "#NatType ≡ /Count : Type", Some(HOLDS))]
    );
}

// A run that judged no item declaring the path asked says so: a stream holding no judgment would otherwise read as one in which nothing was asked.
#[test]
fn a_run_that_judged_nothing_declaring_the_path_asked_says_so() {
    let root = Temporary::new("profile", "unheard");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/nothing", JUDGED);
    assert!(output.status.success(), "{output:?}");

    let said = String::from_utf8(output.stderr).unwrap();
    assert!(
        said.contains("no judgments written: nothing this run judged declares /nothing"),
        "{said}"
    );
}

// A stream that stopped taking what was written to it is said to be cut short as the command ends, and the command goes on: the file alone reads as the recording of a run that stopped there. The control is a stream that takes it all, of which nothing is said.
#[cfg(target_os = "linux")]
#[test]
fn a_recording_a_write_failed_on_is_said_to_be_cut_short() {
    let root = Temporary::new("profile", "cut-short");
    let whole = root.join("stream.pftrace");
    let cut = "recording cut short: no space is left on the device";
    for (stream, says) in [(Path::new("/dev/full"), true), (whole.as_path(), false)] {
        let output = judged(&root, stream, "/three", JUDGED);
        assert!(output.status.success(), "{output:?}");

        let said = String::from_utf8(output.stderr).unwrap();
        assert_eq!(said.contains(cut), says, "{}: {said}", stream.display());
    }
}

/// A match on an equality whose arm leaves out `refl`'s payload, which `Eq` declares as `z`, and one on an option whose arm names `some`'s payload `v`.
const ARMS: &str = "use /std/{Eq, Nat, Option}\n\npub def turned(a: Nat, b: Nat, p: Eq()(a, b)) -> Eq()(b, a) => match p | refl() => Eq/refl() end;\n\npub def held(o: Option(Nat)) -> Nat => match o | some(v) => v | none() => 0 end;\n";

// The certifier names an arm's binder as the arm writes it, and as its constructor declares it where the arm writes none, so what it judges in the arm reads by a name its reader knows: `refl`'s payload, left out, is `z`, and `some`'s is `v`.
#[test]
fn the_certifier_names_an_arm_s_binder_by_the_arm_and_else_by_its_constructor() {
    for (declaration, binder) in [("turned", "z"), ("held", "v")] {
        let root = Temporary::new("profile", declaration);
        let stream = root.join("stream.pftrace");
        let asked = format!("/{declaration}");
        let output = judged(&root, &stream, &asked, ARMS);
        assert!(output.status.success(), "{output:?}");

        let timeline = read(&stream);
        assert!(
            judgments(&timeline)
                .filter(|&at| timeline.slices[at].target.starts_with("curios_cert"))
                .any(|at| ruled(&timeline, at) == (Hearing::TYPING, binder, Some(HOLDS))),
            "the certifier typed no `{binder}` in {:#?}",
            listed(&timeline)
        );
    }
}

/// Two calls of one definition apart in an argument it does not read, each stuck on the other: conversion compares them as calls, finds `a + b` and `c + 1` apart, and holds the two one once it unfolds them.
const UNREAD: &str = "use /std/{Nat, Eq}\n\ndef second(_: Nat, n: Nat) -> Nat => match n | 0 => 0 | k + 1 => k end;\n\npub def unread(a: Nat, b: Nat, c: Nat) -> Eq()(second(a + b, c), second(c + 1, c)) => Eq/refl();\n";

/// The judgments `timeline` holds, each slice holding a question (`curios_tracing::judged!`), by its place among the timeline's slices, in the order they began.
fn judgments(timeline: &Timeline) -> impl Iterator<Item = usize> + '_ {
    (0..timeline.slices.len())
        .filter(move |&at| timeline.slices[at].began.field(QUESTION).is_some())
}

/// The judgment at `at` as a reader names it: its rule, the question it was asked, and what it concluded, `None` for one the stream ends inside or whose rule recorded nothing.
fn ruled(timeline: &Timeline, at: usize) -> (&str, &str, Option<&str>) {
    let slice = &timeline.slices[at];
    (
        slice.name.as_str(),
        slice
            .began
            .field(QUESTION)
            .expect("a judgment holds its question"),
        slice.ended.as_ref().and_then(|ended| ended.field(OUTCOME)),
    )
}

/// Every judgment of `timeline` as a reader names it, for a failure to show.
fn listed(timeline: &Timeline) -> Vec<(&str, &str, Option<&str>)> {
    judgments(timeline).map(|at| ruled(timeline, at)).collect()
}

/// Every field the judgment at `at` holds beside its question and what it concluded, in the order its boundaries wrote them.
fn remarks(timeline: &Timeline, at: usize) -> Vec<(&str, &str)> {
    let slice = &timeline.slices[at];
    slice
        .began
        .fields
        .iter()
        .chain(slice.ended.iter().flat_map(|ended| &ended.fields))
        .filter(|(field, _)| ![QUESTION, OUTCOME].contains(&field.as_str()))
        .map(|(field, value)| (field.as_str(), value.as_str()))
        .collect()
}

/// The judgment that asked the one at `at`: the one a flow leads to it out of, where that one handed its verdict on to it ([`REDUCED`], [`BLOCKED`]), and otherwise the innermost judgment it was begun inside, past every slice between that is no judgment.
fn asker(timeline: &Timeline, at: usize) -> Option<usize> {
    if let Some(continued) = timeline
        .led_from(at)
        .find(|&from| matches!(ruled(timeline, from).2, Some(REDUCED | BLOCKED)))
    {
        return Some(continued);
    }
    let mut inside = timeline.slices[at].parent;
    while let Some(outer) = inside {
        if timeline.slices[outer].began.field(QUESTION).is_some() {
            return Some(outer);
        }
        inside = timeline.slices[outer].parent;
    }

    None
}

/// The outermost judgment the one at `at` stands beneath, the one no judgment asked, or that one itself: whose target names the checker that asked its tree, whichever crate the rules beneath it are written in.
fn outermost(timeline: &Timeline, mut at: usize) -> usize {
    while let Some(asking) = asker(timeline, at) {
        at = asking;
    }

    at
}

/// The judgments the one at `at` asked, in the order they began: those begun inside it, and those a flow out of it leads to.
fn asked(timeline: &Timeline, at: usize) -> Vec<usize> {
    judgments(timeline)
        .filter(|&inner| asker(timeline, inner) == Some(at))
        .collect()
}

/// Whether the judgment at `at` refused what it was asked: the relation fails ([`MISMATCH`]), or its rule stopped short of a verdict ([`FAILED`]), or it was concluded beneath it — it handed back what is left to judge ([`REDUCED`]), or waited and was taken up again ([`BLOCKED`]) — and a judgment it asked refused.
fn refused(timeline: &Timeline, at: usize) -> bool {
    match ruled(timeline, at).2 {
        Some(MISMATCH | FAILED) => true,
        Some(REDUCED | BLOCKED) => asked(timeline, at)
            .into_iter()
            .any(|inner| refused(timeline, inner)),
        _ => false,
    }
}

/// The judgment whose refusal the one at `at` reports: the one a flow leads to it out of, where that one refused ([`MISMATCH`], [`FAILED`]).
fn refusing(timeline: &Timeline, at: usize) -> Option<usize> {
    timeline
        .led_from(at)
        .find(|&from| matches!(ruled(timeline, from).2, Some(MISMATCH | FAILED)))
}

/// The spine of the refusal at `at`: it, then, where it asked no judgment that refused and reports the refusal of another ([`refusing`]), that one, then down from the last the judgment each one on the way asked last that refused, so the innermost refusal, the question the verdict was reached by, stands last.
fn spine(timeline: &Timeline, at: usize) -> Vec<usize> {
    let mut spine = vec![at];
    if !asked(timeline, at)
        .into_iter()
        .any(|inner| refused(timeline, inner))
        && let Some(refusing) = refusing(timeline, at)
    {
        spine.push(refusing);
    }
    while let Some(next) = spine.last().and_then(|&last| {
        asked(timeline, last)
            .into_iter()
            .rev()
            .find(|&inner| refused(timeline, inner))
    }) {
        spine.push(next);
    }

    spine
}

// Two calls are compared by their arguments before either is unfolded, and an operation of the carriers by the chain both checkers share: in each checker's tree, the refused question of the two arguments reads down its spine to the pair of operations the chain decided nothing of, apart from their being no one operation.
#[test]
fn a_refused_comparison_reads_down_to_the_pair_the_chain_decided_nothing_of() {
    let root = Temporary::new("profile", "unread");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/unread", UNREAD);
    assert!(output.status.success(), "{output:?}");

    let timeline = read(&stream);
    for checker in ["curios_elab", "curios_cert"] {
        let reached = judgments(&timeline)
            .filter(|&at| {
                timeline.slices[outermost(&timeline, at)]
                    .target
                    .starts_with(checker)
                    && ruled(&timeline, at).0 == Hearing::CONVERSION
                    && refused(&timeline, at)
            })
            .filter_map(|refusing| spine(&timeline, refusing).last().copied())
            .collect::<Vec<_>>();
        assert!(
            reached.iter().any(|&innermost| {
                ruled(&timeline, innermost)
                    == (
                        Hearing::OPERATION,
                        "#NatAdd(a, b) ≡ #Nat(Succ(1, c))",
                        Some(MISMATCH),
                    )
                    && remarks(&timeline, innermost).contains(&("step", "congruence"))
            }),
            "{checker}'s refused comparisons end at {:#?}",
            reached
                .iter()
                .map(|&innermost| ruled(&timeline, innermost))
                .collect::<Vec<_>>()
        );
    }
}

/// A function type held below another apart two tuples deep in its codomain.
const POSED: &str = "use /std/{Nat, Bool}\n\npub def wrong(g: (x: Nat) -> {Nat, {Nat, Nat}}) -> (Nat) -> {Nat, {Nat, Bool}} => g;\n";

// The elaborator's queue takes a problem up after the step that posed it returned, outside that step's slice: each is read beneath the judgment that posed it all the same, by the flow out of that one's end, so the refused comparison reads down its spine through every problem a step posed in its place, to the pair it was reached by. The problem handed the queue is judged by whoever handed it, around the queue, so what its step poses is taken up inside it.
#[test]
fn a_problem_the_queue_took_up_reads_under_the_problem_that_posed_it() {
    let root = Temporary::new("profile", "posed");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/wrong", POSED);
    assert!(!output.status.success(), "{output:?}");

    let timeline = read(&stream);
    let subsumption = judgments(&timeline)
        .find(|&at| {
            timeline.slices[at].target.starts_with("curios_elab")
                && ruled(&timeline, at).0 == Hearing::SUBSUMPTION
                && refused(&timeline, at)
        })
        .unwrap_or_else(|| {
            panic!(
                "the elaborator refused no subsumption in {:#?}",
                listed(&timeline)
            )
        });
    let down = spine(&timeline, subsumption);
    let read = down
        .iter()
        .map(|&at| ruled(&timeline, at))
        .collect::<Vec<_>>();
    assert_eq!(
        read.iter().take(4).copied().collect::<Vec<_>>(),
        [
            (
                Hearing::SUBSUMPTION,
                "(x: #NatType) -> {#NatType, {#NatType, #NatType}} ≤ (#NatType) -> {#NatType, {#NatType, #BoolType}}",
                Some(MISMATCH),
            ),
            (
                Hearing::SUBSUMPTION,
                "{#NatType, {#NatType, #NatType}} ≤ {#NatType, {#NatType, #BoolType}}",
                Some(REDUCED),
            ),
            (
                Hearing::CONVERSION,
                "{#NatType, #NatType} ≡ {#NatType, #BoolType} : Type",
                Some(REDUCED),
            ),
            (
                Hearing::CONVERSION,
                "#NatType ≡ #BoolType : Type",
                Some(MISMATCH),
            ),
        ],
        "{read:#?}"
    );
    assert_eq!(timeline.slices[down[1]].parent, Some(down[0]), "{read:#?}");
    for pair in down[1..4].windows(2) {
        assert!(
            timeline.led_from(pair[1]).any(|from| from == pair[0]),
            "{read:#?}"
        );
    }
}

/// A family whose constructor states an index of another type: refused while the family is judged, where its report is built.
const INDEXED: &str = "use /std/{Nat}\n\npub induct T: (n: Nat) -> pub Type\n| c(): (true)\nend\n";

// A refusal's report asks the comparison it reports again, for the pair it parted on, as a question of its own: built while the item is judged, as a family's entries' report is, it writes nothing of that into the stream, so the refused subsumption is asked once.
#[test]
fn a_refusal_s_report_writes_no_judgment_of_its_own() {
    let root = Temporary::new("profile", "reported");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/T", INDEXED);
    assert!(!output.status.success(), "{output:?}");

    let timeline = read(&stream);
    let question = "#BoolType ≤ #NatType";
    assert_eq!(
        judgments(&timeline)
            .filter(|&at| ruled(&timeline, at).1 == question)
            .count(),
        1,
        "{:#?}",
        listed(&timeline)
    );
}

// The elaborator types each term it is handed, as the certifier does: a term checked at a type reads as whether it has that type, the term written as it was handed, and a term whose type is asked reads with the type it was given. A check refused reads down to the comparison that refused it, and concludes a mismatch however its report is built.
#[test]
fn each_term_the_elaborator_types_is_a_judgment() {
    let root = Temporary::new("profile", "elaborated");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/wrong", POSED);
    assert!(!output.status.success(), "{output:?}");

    let timeline = read(&stream);
    let typed = judgments(&timeline)
        .filter(|&at| {
            timeline.slices[at].target.starts_with("curios_elab")
                && ruled(&timeline, at).0 == Hearing::TYPING
        })
        .collect::<Vec<_>>();
    let shown = typed
        .iter()
        .map(|&at| ruled(&timeline, at))
        .collect::<Vec<_>>();
    let inferred = typed
        .iter()
        .copied()
        .find(|&at| ruled(&timeline, at).1 == "/sys/Nat/Nat")
        .unwrap_or_else(|| panic!("the elaborator inferred no `/sys/Nat/Nat` in {shown:#?}"));
    assert_eq!(
        (ruled(&timeline, inferred).2, remarks(&timeline, inferred)),
        (Some(HOLDS), vec![("type", "Type")])
    );
    let checked = typed
        .iter()
        .copied()
        .find(|&at| ruled(&timeline, at).1 == "g : (#NatType) -> {#NatType, {#NatType, #BoolType}}")
        .unwrap_or_else(|| panic!("the elaborator checked no `g` in {shown:#?}"));
    assert_eq!(ruled(&timeline, checked).2, Some(MISMATCH));
    assert_eq!(
        asked(&timeline, checked)
            .into_iter()
            .map(|asked| {
                let (rule, _, outcome) = ruled(&timeline, asked);
                (rule, outcome)
            })
            .collect::<Vec<_>>(),
        [(Hearing::SUBSUMPTION, Some(MISMATCH))]
    );
}

/// A numeral handed to a function whose parameter's type the numeral's own call gives, after the call that took the function has returned.
const WAITED: &str = "use /std/{Nat}\n\npub def same(@T: Type, x: T) -> T => x;\n\npub def later() -> Nat => same((y) => y)(5);\n";

// A check whose type is not yet known waits, and is retried once its type is: the attempt that waited concludes `blocked`, and the retry, a judgment of its own taken up after that attempt ended, is read beneath it by the flow out of its end, the check run again beneath the retry.
#[test]
fn a_check_retried_after_it_waited_reads_beneath_the_attempt_that_waited() {
    let root = Temporary::new("profile", "waited");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/later", WAITED);
    assert!(output.status.success(), "{output:?}");

    let timeline = read(&stream);
    let waited = judgments(&timeline)
        .find(|&at| {
            let (rule, question, outcome) = ruled(&timeline, at);
            timeline.slices[at].target.starts_with("curios_elab")
                && rule == Hearing::TYPING
                && question.starts_with("5 : ")
                && outcome == Some(BLOCKED)
        })
        .unwrap_or_else(|| {
            panic!(
                "the elaborator's check of `5` did not wait in {:#?}",
                listed(&timeline)
            )
        });
    let question = ruled(&timeline, waited).1;
    let retried = timeline
        .led_to(waited)
        .filter(|&retry| ruled(&timeline, retry) == (Hearing::RETRY, question, Some(HOLDS)))
        .collect::<Vec<_>>();
    let [retry] = retried[..] else {
        panic!(
            "the check that waited was not retried once in {:#?}",
            listed(&timeline)
        );
    };
    assert_eq!(asker(&timeline, retry), Some(waited));
    assert!(
        asked(&timeline, retry)
            .into_iter()
            .any(|again| ruled(&timeline, again) == (Hearing::TYPING, question, Some(HOLDS))),
        "{:#?}",
        listed(&timeline)
    );
}

// A declaration's judgments are a function of the declaration: judged twice, it is written as the same judgments, each beneath the same one with the same fields and linked by the same flows, whatever times they were taken at.
#[test]
fn a_declaration_judged_twice_is_written_alike() {
    let written = |name: &str| {
        let root = Temporary::new("profile", name);
        let stream = root.join("stream.pftrace");
        let output = judged(&root, &stream, "/both", ENTAILED);
        assert!(!output.status.success(), "{output:?}");

        let timeline = read(&stream);
        let slices = timeline
            .slices
            .iter()
            .map(|slice| {
                (
                    slice.thread,
                    slice.target.clone(),
                    slice.name.clone(),
                    slice.parent,
                    slice.began.fields.clone(),
                    slice.ended.as_ref().map(|ended| ended.fields.clone()),
                )
            })
            .collect::<Vec<_>>();
        (slices, timeline.flows)
    };

    let first = written("twice-first");
    assert!(!first.1.is_empty(), "no flow in {first:#?}");
    assert_eq!(first, written("twice-second"));
}

// Unification writes each candidate it is offered for a metavariable as a judgment, and the certifier each term it types: a check against a type, and beneath it the type inferred for the term.
#[test]
fn a_solution_and_a_typing_are_each_a_judgment() {
    let root = Temporary::new("profile", "typed");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/unread", UNREAD);
    assert!(output.status.success(), "{output:?}");

    let timeline = read(&stream);
    assert!(
        judgments(&timeline).any(|at| {
            let (rule, question, outcome) = ruled(&timeline, at);
            timeline.slices[at].target.starts_with("curios_elab")
                && rule == Hearing::SOLUTION
                && question.ends_with(" := #NatType")
                && outcome == Some(HOLDS)
        }),
        "{:#?}",
        listed(&timeline)
    );
    let checked = judgments(&timeline)
        .find(|&at| {
            let (rule, question, _) = ruled(&timeline, at);
            timeline.slices[at].target.starts_with("curios_cert")
                && rule == Hearing::TYPING
                && question == "a : #NatType"
        })
        .unwrap_or_else(|| {
            panic!(
                "the certifier checked no `a : #NatType` in {:#?}",
                listed(&timeline)
            )
        });
    assert_eq!(
        asked(&timeline, checked)
            .into_iter()
            .map(|asked| (ruled(&timeline, asked), remarks(&timeline, asked)))
            .collect::<Vec<_>>(),
        [(
            (Hearing::TYPING, "a", Some(HOLDS)),
            vec![("type", "#NatType")]
        )]
    );
}

/// One declaration asking a bound twice: for `small(y)` the hypothesis `y < 3` proves it, and for `small(y + 9)` nothing in scope does.
const ENTAILED: &str = "use /std/{Nat}\nuse /std/Bool/{Holds}\n\npub def small(x: Nat, @_: Holds(x < 5)) -> Nat => x;\n\npub def both(y: Nat, @below: Holds(y < 3)) -> Nat => small(y) + small(y + 9);\n";

// The procedure that proves a bound writes a judgment of it, the bound its question, in force while it works: the check of the proof it wrote reads beneath it, and a bound it proves nothing of is refused there.
#[test]
fn the_check_of_a_proof_written_for_a_bound_reads_beneath_the_bound_s_entailment() {
    let root = Temporary::new("profile", "entailed");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/both", ENTAILED);
    assert!(!output.status.success(), "{output:?}");

    let timeline = read(&stream);
    let entailed = judgments(&timeline)
        .filter(|&at| ruled(&timeline, at).0 == Hearing::ENTAILMENT)
        .collect::<Vec<_>>();
    let shown = entailed
        .iter()
        .map(|&at| ruled(&timeline, at))
        .collect::<Vec<_>>();
    assert!(
        entailed.iter().any(|&proved| {
            ruled(&timeline, proved).2 == Some(HOLDS)
                && asked(&timeline, proved).into_iter().any(|checked| {
                    let (rule, question, outcome) = ruled(&timeline, checked);
                    rule == Hearing::TYPING
                        && question.contains("/std/Int/linear/whole(")
                        && outcome == Some(HOLDS)
                })
        }),
        "no bound proved by a proof checked beneath it in {shown:#?}"
    );
    assert!(
        shown
            .iter()
            .any(|&(_, question, outcome)| outcome == Some(MISMATCH)
                && question.contains("/std/ops/Add")),
        "no bound refused in {shown:#?}"
    );
}

// A hole a declaration closes on unsolved is a judgment of its own, refused, outside every other: the declaration reads as one refused tree, whose spine runs from the hole to the bound's refused judgment, asked inside a typing that holds.
#[test]
fn a_declaration_closed_on_an_undischarged_bound_reads_down_to_the_bound_s_entailment() {
    let root = Temporary::new("profile", "closed");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/both", ENTAILED);
    assert!(!output.status.success(), "{output:?}");

    let timeline = read(&stream);
    let trees = refused_trees(&timeline);
    let [hole] = trees[..] else {
        panic!("not one refused tree in {:#?}", listed(&timeline));
    };
    assert_eq!(ruled(&timeline, hole).0, Hearing::SOLUTION);
    let read = spine(&timeline, hole)
        .into_iter()
        .map(|at| ruled(&timeline, at))
        .collect::<Vec<_>>();
    assert!(
        read.get(1).is_some_and(|&(rule, question, outcome)| {
            rule == Hearing::ENTAILMENT
                && outcome == Some(MISMATCH)
                && question.contains("/std/ops/Add")
        }),
        "the hole is not read down to the bound's entailment in {read:#?}"
    );
}

/// The elaborator's judgments that refused and that no judgment asked: each the root of a refused tree.
fn refused_trees(timeline: &Timeline) -> Vec<usize> {
    judgments(timeline)
        .filter(|&at| {
            timeline.slices[at].target.starts_with("curios_elab")
                && asker(timeline, at).is_none()
                && refused(timeline, at)
        })
        .collect()
}

/// A local definition applied to itself: generalization is the top level's, so the local one's level would need to be strictly below itself.
const SELF_APPLIED: &str = "pub def self_applied: (@A: Type, x: A) -> A =\n    let id(@A: Type, x: A) -> A => x;\n    id(id);\n";

// The levels a declaration closes on are one judgment, its question the constraints they are held to: a conflict among them refuses it, each constraint of the least conflict a level judgment refused beneath it, so the declaration reads as one refused tree down to a constraint of its conflict.
#[test]
fn a_declaration_whose_levels_conflict_reads_down_to_a_constraint_of_the_conflict() {
    let root = Temporary::new("profile", "levels");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/self_applied", SELF_APPLIED);
    assert!(!output.status.success(), "{output:?}");

    let timeline = read(&stream);
    let trees = refused_trees(&timeline);
    let [levels] = trees[..] else {
        panic!("not one refused tree in {:#?}", listed(&timeline));
    };
    assert_eq!(ruled(&timeline, levels).0, Hearing::LEVELS);
    let read = spine(&timeline, levels)
        .into_iter()
        .map(|at| ruled(&timeline, at))
        .collect::<Vec<_>>();
    assert!(
        read.last().is_some_and(|&(rule, question, outcome)| {
            rule == Hearing::LEVEL && outcome == Some(MISMATCH) && question.contains(" ≤ ")
        }),
        "the levels are not read down to a constraint of their conflict in {read:#?}"
    );
}

/// A scheme that states a bound of its own, `lt`'s on the levels of its two arguments, used in a body, which closes at levels decided, and a bound whose second conjunct holds that use: the proof written for the conjunction names the use again, where its levels are decided already.
const RESTATED: &str = "use /std/{Nat, Bool}\nuse /std/Bool/{Holds}\n\npub def tie(@T: Type, _: T) -> Type => T;\n\npub def lt(F: (Type) -> Type, G: (Type) -> Type) -> Type => G(tie(F));\n\npub def same(T: Type) -> Type => T;\n\npub def ok(_: Type, x: Nat) -> Bool => x < 5;\n\npub def two(x: Nat) -> Bool => ok(lt(same, same), x) && ok(lt(same, same), x + 1);\n\npub def small(x: Nat, @_: Holds(two(x))) -> Nat => x;\n\npub def twice(y: Nat, @a: Holds(y < 5), @b: Holds(y + 1 < 5)) -> Nat => small(y);\n";

// A bound a scheme restates at a use whose levels are decided is decided as it is asked, and judged there as a constraint a comparison raises is: a level judgment of it, holding.
#[test]
fn a_bound_a_scheme_restates_at_decided_levels_is_a_level_judgment() {
    let root = Temporary::new("profile", "restated");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/twice", RESTATED);
    assert!(output.status.success(), "{output:?}");

    let timeline = read(&stream);
    let levels = judgments(&timeline)
        .map(|at| ruled(&timeline, at))
        .filter(|(rule, ..)| *rule == Hearing::LEVEL)
        .collect::<Vec<_>>();
    assert!(
        levels.contains(&(Hearing::LEVEL, "1 ≤ 1", Some(HOLDS))),
        "the bound `lt` restates is not judged in {levels:#?}"
    );
}

const ESCAPING: &str = "pub def escaping: Type =\n    let apply(@A: Type, _: (X: Type, x: X) -> A) -> Type => A;\n    apply((Y, x) => x);\n";

// A candidate a scope check refuses names what it found out of the hole's scope: `apply`'s `A` is born outside the lambda, whose body offers it `Y`, the lambda's own binder.
#[test]
fn a_candidate_a_scope_check_refuses_names_what_is_out_of_the_hole_s_scope() {
    let root = Temporary::new("profile", "escaping");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/escaping", ESCAPING);
    assert!(!output.status.success(), "{output:?}");

    let timeline = read(&stream);
    assert!(
        judgments(&timeline).any(|at| {
            let (rule, _, outcome) = ruled(&timeline, at);
            let remarks = remarks(&timeline, at);
            rule == Hearing::SOLUTION
                && outcome == Some(MISMATCH)
                && remarks.contains(&("check", "scope check"))
                && remarks.contains(&("name", "Y"))
        }),
        "{:#?}",
        listed(&timeline)
    );
}

const RESTRICTED: &str = "use /std/{Eq, Nat}\n\ndef pick(@A: Type, @v: A, _: Nat) -> Eq(@A)(v, v) => Eq/refl();\ndef both(@A: Type, @v: A, _: Eq(@A)(v, v), _: Eq(@A)(v, v)) -> Nat => 0;\n\npub def restricted(d: Nat) -> Nat =>\n    let s: Eq(@Nat)(d, d) = Eq/refl();\n    let r = (() => let x = d; pick(x))();\n    both(r, s);\n";

// A hole its block leaves unsolved is restricted to the binders that remain where the block ends, which solves it to a stand-in: `pick`'s `v` is born over the block's `x`, and the block ends with it unsolved.
#[test]
fn a_hole_restricted_where_its_block_ends_is_a_solution_that_holds() {
    let root = Temporary::new("profile", "restricted");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/restricted", RESTRICTED);
    assert!(output.status.success(), "{output:?}");

    let timeline = read(&stream);
    assert!(
        judgments(&timeline).any(|at| {
            let (rule, _, outcome) = ruled(&timeline, at);
            rule == Hearing::SOLUTION
                && outcome == Some(HOLDS)
                && remarks(&timeline, at) == [("check", "restriction")]
        }),
        "{:#?}",
        listed(&timeline)
    );
}
