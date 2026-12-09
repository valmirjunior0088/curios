//! What `--profile` asks of an invocation: the stream it files, which `curios profile` folds, and the map a sampling profiler names a hosted program's functions by, written only where it is asked; the bytes a stream reads a stage taking as its program grows, which no count the compiler keeps sees; and the judgments `--judgments` writes into the stream, read back as the trees both checkers asked them in.

use {
    curios::CABINET,
    curios_cert::CERTIFY_DECLARATION,
    curios_common::test_support::*,
    curios_core::Hearing,
    curios_elab::DECLARATION,
    curios_erase::{ERASE_ITEM, EVALUATE_ITEM},
    curios_parse::RUN_PARSER,
    curios_profile::{Judged, fold_at},
    curios_tracing::{BLOCKED, HOLDS, MISMATCH, REDUCED},
    std::{
        fs,
        io::Write,
        iter,
        path::{Path, PathBuf},
        process::{Command, Output, Stdio},
    },
};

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

// A group is one item, so a fold's costliest group is one declaration and never several summed: the witnesses of one module are each a row of one call, under the elaborator's span, the certifier's and erasure's.
#[test]
fn a_profile_reads_each_witness_of_a_module_as_a_group_of_its_own() {
    let root = Temporary::new("profile", "witnesses");
    let stream = root.join("stream.pftrace");
    let (output, map) = run(&root, WITNESSES, &["--profile", stream.to_str().unwrap()]);
    let _ = fs::remove_file(&map);
    assert!(output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    for span in [DECLARATION, CERTIFY_DECLARATION, ERASE_ITEM] {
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
            EVALUATE_ITEM,
        )
    });

    assert!(
        wide * 2 < narrow * 5,
        "evaluating ten values takes {narrow} bytes over 100 constructors and {wide} over 200"
    );
}

/// A value held to a type it names through another declaration: each checker asks whether the value's type may stand where the one named is wanted.
const JUDGED: &str = "pub let Count: Type = /std/Nat;\npub let three: Count = 3;\n";

/// `curios check` over `program` on standard input in `root`, filing the judgments of `asked` at `stream`: what it answered.
fn judged(root: &Path, stream: &Path, asked: &str, program: &str) -> Output {
    fs::create_dir_all(root).unwrap();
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
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(program.as_bytes())
        .unwrap();

    child.wait_with_output().unwrap()
}

// The judgments both checkers make in the declaration asked are read back from the stream as the trees they were asked in: each holds the value to the type it names by one subsumption, which the certifier decides by a conversion asked inside it.
#[test]
fn the_judgments_both_checkers_make_in_the_declaration_asked_read_back_as_trees() {
    let root = Temporary::new("profile", "judgments");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/stdin/three", JUDGED);
    assert!(output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    assert!(profile.summaries.is_empty(), "{:#?}", profile.summaries);
    let question = "#NatType ≤ /stdin/Count";
    let asked_by = |checker: &str| {
        every(&profile.judged)
            .into_iter()
            .filter(|judged| judged.target.starts_with(checker))
            .find(|judged| judged.question == question)
            .unwrap_or_else(|| panic!("{checker} asked no `{question}` in {:#?}", profile.judged))
    };
    let (elaborated, certified) = (asked_by("curios_elab"), asked_by("curios_cert"));
    for judged in [elaborated, certified] {
        assert_eq!(
            (judged.rule.as_str(), judged.outcome.as_deref()),
            (Hearing::SUBSUMPTION, Some(HOLDS)),
            "{judged:#?}"
        );
    }
    assert_eq!(
        certified
            .asked
            .iter()
            .map(|asked| (
                asked.rule.as_str(),
                asked.question.as_str(),
                asked.outcome.as_deref()
            ))
            .collect::<Vec<_>>(),
        [(
            Hearing::CONVERSION,
            "#NatType ≡ /stdin/Count : Type",
            Some(HOLDS)
        )]
    );
}

// A run that judged no item declaring the path asked says so: a stream holding no judgment would otherwise read as one in which nothing was asked.
#[test]
fn a_run_that_judged_nothing_declaring_the_path_asked_says_so() {
    let root = Temporary::new("profile", "unheard");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/stdin/nothing", JUDGED);
    assert!(output.status.success(), "{output:?}");

    let said = String::from_utf8(output.stderr).unwrap();
    assert!(
        said.contains("no judgments written: nothing this run judged declares /stdin/nothing"),
        "{said}"
    );
}

/// Absorption over three atoms of one head: the decision diagram holds it once `p(a + b)` and `p(b + a)` are classed one, and the classing finds `p(c + 1)` apart from them.
const ABSORBED: &str = "use /std/{Nat, Bool, Eq}\n\npub let absorbed(a: Nat, b: Nat, c: Nat, p: (Nat) -> Bool) -> Eq()(p(a + b) || (p(b + a) && p(c + 1)), p(a + b)) => Eq/refl();\n";

/// Each of `judged`, and every judgment it asked, outermost first.
fn every<'j>(judged: impl IntoIterator<Item = &'j Judged>) -> Vec<&'j Judged> {
    judged
        .into_iter()
        .flat_map(|judged| iter::once(judged).chain(every(&judged.asked)))
        .collect()
}

// A classing finds two atoms apart by its checker's conversion, which hands their arguments to the carriers' algebra both checkers share: in each checker's tree, the refused question reads down its spine to the pair no reader of the algebra decided anything of, apart from their being no one operation.
#[test]
fn a_refused_comparison_reads_down_to_the_pair_the_readers_decided_nothing_of() {
    let root = Temporary::new("profile", "absorbed");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/stdin/absorbed", ABSORBED);
    assert!(output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    for checker in ["curios_elab", "curios_cert"] {
        let trees = profile
            .judged
            .iter()
            .filter(|judged| judged.target.starts_with(checker));
        let reached = every(trees)
            .into_iter()
            .filter(|judged| judged.rule == Hearing::CLASSING && judged.refused())
            .filter_map(|classing| classing.spine(&profile.judged).last().copied())
            .collect::<Vec<_>>();
        assert!(
            reached.iter().any(|innermost| {
                innermost.rule == Hearing::ALGEBRA
                    && innermost.question == "#NatAdd(a, b) ≡ #Nat(Succ(1, c))"
                    && innermost.outcome.as_deref() == Some(MISMATCH)
                    && innermost
                        .fields
                        .contains(&("step".to_string(), "congruence".to_string()))
            }),
            "{checker}'s refused classings end at {reached:#?}"
        );
    }
}

/// A function type held below another apart two tuples deep in its codomain.
const POSED: &str = "use /std/{Nat, Bool}\n\npub let wrong(g: (x: Nat) -> {Nat, {Nat, Nat}}) -> (Nat) -> {Nat, {Nat, Bool}} => g;\n";

// The elaborator's queue takes a problem up after the step that posed it returned, outside that step's slice: each is read beneath the judgment that posed it all the same, so the refused comparison reads down its spine through every problem a step posed in its place, to the pair it was reached by.
#[test]
fn a_problem_the_queue_took_up_reads_under_the_problem_that_posed_it() {
    let root = Temporary::new("profile", "posed");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/stdin/wrong", POSED);
    assert!(!output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    let refused = every(&profile.judged)
        .into_iter()
        .find(|judged| {
            judged.target.starts_with("curios_elab")
                && judged.rule == Hearing::SUBSUMPTION
                && judged.refused()
        })
        .unwrap_or_else(|| {
            panic!(
                "the elaborator refused no subsumption in {:#?}",
                profile.judged
            )
        });
    let spine = refused.spine(&profile.judged);
    assert_eq!(
        spine
            .iter()
            .take(4)
            .map(|judged| (
                judged.rule.as_str(),
                judged.outcome.as_deref(),
                judged.question.as_str()
            ))
            .collect::<Vec<_>>(),
        [
            (
                Hearing::SUBSUMPTION,
                Some(MISMATCH),
                "(x: #NatType) -> {#NatType, {#NatType, #NatType}} ≤ (#NatType) -> {#NatType, {#NatType, #BoolType}}"
            ),
            (
                Hearing::SUBSUMPTION,
                Some(REDUCED),
                "{#NatType, {#NatType, #NatType}} ≤ {#NatType, {#NatType, #BoolType}}"
            ),
            (
                Hearing::CONVERSION,
                Some(REDUCED),
                "{#NatType, #NatType} ≡ {#NatType, #BoolType} : Type"
            ),
            (
                Hearing::CONVERSION,
                Some(MISMATCH),
                "#NatType ≡ #BoolType : Type"
            ),
        ],
        "{spine:#?}"
    );
    for pair in spine[..4].windows(2) {
        assert_eq!(pair[1].posed_by, pair[0].judgment, "{spine:#?}");
    }
}

// The elaborator types each term it is handed, as the certifier does: a term checked at a type reads as whether it has that type, the term written as it was handed, and a term whose type is asked reads with the type it was given. A check refused reads down to the comparison that refused it, and concludes a mismatch however its report is built.
#[test]
fn each_term_the_elaborator_types_is_a_judgment() {
    let root = Temporary::new("profile", "elaborated");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/stdin/wrong", POSED);
    assert!(!output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    let typed = every(&profile.judged)
        .into_iter()
        .filter(|judged| judged.target.starts_with("curios_elab") && judged.rule == Hearing::TYPING)
        .collect::<Vec<_>>();
    let inferred = typed
        .iter()
        .find(|judged| judged.question == "/sys/Nat/Nat")
        .unwrap_or_else(|| panic!("the elaborator inferred no `/sys/Nat/Nat` in {typed:#?}"));
    assert_eq!(
        (inferred.outcome.as_deref(), inferred.fields.clone()),
        (Some(HOLDS), vec![("type".to_string(), "Type".to_string())]),
        "{inferred:#?}"
    );
    let checked = typed
        .iter()
        .find(|judged| judged.question == "g : (#NatType) -> {#NatType, {#NatType, #BoolType}}")
        .unwrap_or_else(|| panic!("the elaborator checked no `g` in {typed:#?}"));
    assert_eq!(checked.outcome.as_deref(), Some(MISMATCH), "{checked:#?}");
    assert_eq!(
        checked
            .asked
            .iter()
            .map(|asked| (asked.rule.as_str(), asked.outcome.as_deref()))
            .collect::<Vec<_>>(),
        [(Hearing::SUBSUMPTION, Some(MISMATCH))],
        "{checked:#?}"
    );
}

/// A numeral handed to a function whose parameter's type the numeral's own call gives, after the call that took the function has returned.
const WAITED: &str = "use /std/{Nat}\n\npub let same(@T: Type, x: T) -> T => x;\n\npub let later() -> Nat => same((y) => y)(5);\n";

// A check whose type is not yet known waits, and is taken up again once its type is: the attempt that waited concludes `blocked`, and the check taken up after that attempt ended is read beneath it.
#[test]
fn a_check_taken_up_after_it_waited_reads_beneath_the_attempt_that_waited() {
    let root = Temporary::new("profile", "waited");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/stdin/later", WAITED);
    assert!(output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    let waited = every(&profile.judged)
        .into_iter()
        .find(|judged| {
            judged.target.starts_with("curios_elab")
                && judged.rule == Hearing::TYPING
                && judged.outcome.as_deref() == Some(BLOCKED)
        })
        .unwrap_or_else(|| {
            panic!(
                "no check of the elaborator's waited in {:#?}",
                profile.judged
            )
        });
    assert!(waited.question.starts_with("5 : "), "{waited:#?}");
    assert!(
        waited
            .asked
            .iter()
            .any(|asked| asked.rule == Hearing::TYPING
                && asked.question == waited.question
                && asked.posed_by == waited.judgment
                && asked.outcome.as_deref() == Some(HOLDS)),
        "{waited:#?}"
    );
}

// Unification writes each candidate it is offered for a metavariable as a judgment, and the certifier each term it types: a check against a type, and beneath it the type inferred for the term.
#[test]
fn a_solution_and_a_typing_are_each_a_judgment() {
    let root = Temporary::new("profile", "typed");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/stdin/absorbed", ABSORBED);
    assert!(output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    let judged = every(&profile.judged);
    assert!(
        judged
            .iter()
            .any(|judged| judged.target.starts_with("curios_elab")
                && judged.rule == Hearing::SOLUTION
                && judged.question.ends_with(" := #BoolType")
                && judged.outcome.as_deref() == Some(HOLDS)),
        "{judged:#?}"
    );
    let checked = judged
        .iter()
        .find(|judged| {
            judged.target.starts_with("curios_cert")
                && judged.rule == Hearing::TYPING
                && judged.question == "a : #NatType"
        })
        .unwrap_or_else(|| panic!("the certifier checked no `a : #NatType` in {judged:#?}"));
    assert_eq!(
        checked
            .asked
            .iter()
            .map(|asked| (
                asked.rule.as_str(),
                asked.question.as_str(),
                asked.outcome.as_deref(),
                asked.fields.clone()
            ))
            .collect::<Vec<_>>(),
        [(
            Hearing::TYPING,
            "a",
            Some(HOLDS),
            vec![("type".to_string(), "#NatType".to_string())]
        )],
        "{checked:#?}"
    );
}

/// One declaration asking a bound twice: for `small(y)` the hypothesis `y < 3` proves it, and for `small(y + 9)` nothing in scope does.
const ENTAILED: &str = "use /std/{Nat}\nuse /std/Bool/{Holds}\n\npub let small(x: Nat, @_: Holds(x < 5)) -> Nat => x;\n\npub let both(y: Nat, @below: Holds(y < 3)) -> Nat => small(y) + small(y + 9);\n";

// The procedure that proves a bound writes a judgment of it, the bound its question, in force while it works: the check of the proof it wrote reads beneath it, and a bound it proves nothing of is refused there.
#[test]
fn the_check_of_a_proof_written_for_a_bound_reads_beneath_the_bound_s_entailment() {
    let root = Temporary::new("profile", "entailed");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/stdin/both", ENTAILED);
    assert!(!output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    let entailed = every(&profile.judged)
        .into_iter()
        .filter(|judged| judged.rule == Hearing::ENTAILMENT)
        .collect::<Vec<_>>();
    assert!(
        entailed.iter().any(|proved| {
            proved.outcome.as_deref() == Some(HOLDS)
                && proved.asked.iter().any(|checked| {
                    checked.rule == Hearing::TYPING
                        && checked.question.starts_with("/std/Nat/le/add(")
                        && checked.outcome.as_deref() == Some(HOLDS)
                })
        }),
        "no bound proved by a proof checked beneath it in {entailed:#?}"
    );
    assert!(
        entailed.iter().any(|refused| {
            refused.outcome.as_deref() == Some(MISMATCH)
                && refused.question.contains("/std/ops/Add")
        }),
        "no bound refused in {entailed:#?}"
    );
}

// A hole a declaration closes on unsolved is a judgment of its own, refused, outside every other: the declaration reads as one refused tree, whose spine runs from the hole to the bound's refused judgment, asked inside a typing that holds.
#[test]
fn a_declaration_closed_on_an_undischarged_bound_reads_down_to_the_bound_s_entailment() {
    let root = Temporary::new("profile", "closed");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/stdin/both", ENTAILED);
    assert!(!output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    let refused = profile
        .judged
        .iter()
        .filter(|judged| judged.target.starts_with("curios_elab") && judged.refused())
        .collect::<Vec<_>>();
    let [hole] = &refused[..] else {
        panic!("not one refused tree in {:#?}", profile.judged);
    };
    assert_eq!(hole.rule, Hearing::SOLUTION);
    let spine = hole.spine(&profile.judged);
    assert!(
        spine.get(1).is_some_and(|refusing| {
            refusing.rule == Hearing::ENTAILMENT
                && refusing.outcome.as_deref() == Some(MISMATCH)
                && refusing.question.contains("/std/ops/Add")
        }),
        "the hole is not read down to the bound's entailment in {spine:#?}"
    );
}

/// A local definition applied to itself: generalization is the top level's, so the local one's level would need to be strictly below itself.
const SELF_APPLIED: &str = "pub let self_applied: (@A: Type, x: A) -> A =\n    let id(@A: Type, x: A) -> A => x;\n    id(id);\n";

// The levels a declaration closes on are one judgment, its question the constraints they are held to: a conflict among them refuses it, each constraint of the least conflict a level judgment refused beneath it, so the declaration reads as one refused tree down to a constraint of its conflict.
#[test]
fn a_declaration_whose_levels_conflict_reads_down_to_a_constraint_of_the_conflict() {
    let root = Temporary::new("profile", "levels");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/stdin/self_applied", SELF_APPLIED);
    assert!(!output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    let refused = profile
        .judged
        .iter()
        .filter(|judged| judged.target.starts_with("curios_elab") && judged.refused())
        .collect::<Vec<_>>();
    let [levels] = &refused[..] else {
        panic!("not one refused tree in {:#?}", profile.judged);
    };
    assert_eq!(levels.rule, Hearing::LEVELS);
    let spine = levels.spine(&profile.judged);
    assert!(
        spine.last().is_some_and(|constraint| {
            constraint.rule == Hearing::LEVEL
                && constraint.outcome.as_deref() == Some(MISMATCH)
                && constraint.question.contains(" ≤ ")
        }),
        "the levels are not read down to a constraint of their conflict in {spine:#?}"
    );
}

const ESCAPING: &str = "pub let escaping: Type =\n    let apply(@A: Type, _: (X: Type, x: X) -> A) -> Type => A;\n    apply((Y, x) => x);\n";

// A candidate a scope check refuses names what it found out of the hole's scope: `apply`'s `A` is born outside the lambda, whose body offers it `Y`, the lambda's own binder.
#[test]
fn a_candidate_a_scope_check_refuses_names_what_is_out_of_the_hole_s_scope() {
    let root = Temporary::new("profile", "escaping");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/stdin/escaping", ESCAPING);
    assert!(!output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    let judged = every(&profile.judged);
    assert!(
        judged.iter().any(|judged| judged.rule == Hearing::SOLUTION
            && judged.outcome.as_deref() == Some(MISMATCH)
            && judged
                .fields
                .contains(&("check".to_string(), "scope check".to_string()))
            && judged
                .fields
                .contains(&("name".to_string(), "Y".to_string()))),
        "{judged:#?}"
    );
}

const RESTRICTED: &str = "use /std/{Eq, Nat}\n\nlet pick(@A: Type, @v: A, _: Nat) -> Eq(@A)(v, v) => Eq/refl();\nlet both(@A: Type, @v: A, _: Eq(@A)(v, v), _: Eq(@A)(v, v)) -> Nat => 0;\n\npub let restricted(d: Nat) -> Nat =>\n    let s: Eq(@Nat)(d, d) = Eq/refl();\n    let r = (() => let x = d; pick(x))();\n    both(r, s);\n";

// A hole its block leaves unsolved is restricted to the binders that remain where the block ends, which solves it to a stand-in: `pick`'s `v` is born over the block's `x`, and the block ends with it unsolved.
#[test]
fn a_hole_restricted_where_its_block_ends_is_a_solution_that_holds() {
    let root = Temporary::new("profile", "restricted");
    let stream = root.join("stream.pftrace");
    let output = judged(&root, &stream, "/stdin/restricted", RESTRICTED);
    assert!(output.status.success(), "{output:?}");

    let profile = fold_at(&stream).unwrap_or_else(|error| panic!("{}: {error}", stream.display()));
    let judged = every(&profile.judged);
    assert!(
        judged.iter().any(|judged| judged.rule == Hearing::SOLUTION
            && judged.outcome.as_deref() == Some(HOLDS)
            && judged.fields == [("check".to_string(), "restriction".to_string())]),
        "{judged:#?}"
    );
}
