//! What a run reports, from task files of the test's own whose commands are `true` and `false`, which every platform the runner builds for has, each run in a setting of the test's own.

use {
    super::*,
    crate::test_support::*,
    crate::tree::test_support::*,
    crate::*,
    std::time::{SystemTime, UNIX_EPOCH},
};

/// The tree whose file `a` holds `steps`, read in `setting`.
fn tree(setting: &Setting, steps: &str) -> Tree {
    tree_in(setting, TOP, &[("a", &format!("what = \"A\"\n{steps}"))]).unwrap()
}

fn group() -> Name {
    vec!["a".to_string()]
}

/// A step behind one that did not pass is not run, since what it reads is not there, and a step that reads nothing of the failure goes on: each writes a file where it runs, and the run hands back that not every step passed.
#[test]
fn a_step_behind_one_that_failed_is_not_run_and_the_rest_go_on() {
    let setting = scratch("behind");
    let tree = tree(
        &setting,
        "[broken]\nwhat = \"B\"\nrun = [[\"false\"]]\n[behind]\nwhat = \"Behind\"\nrequires = [\".a.broken\"]\nrun = [{ write = \"behind\", contents = \"ran\" }]\n[apart]\nwhat = \"Apart\"\nrun = [{ write = \"apart\", contents = \"ran\" }]\n",
    );

    let performed = perform(&setting, &tree, &group(), &GivenValues::new());
    let behind_ran = setting.root.join("behind").exists();
    let apart_ran = setting.root.join("apart").exists();
    let _ = fs::remove_dir_all(&setting.root);

    assert_eq!(performed, Ok(false));
    assert!(!behind_ran, "a step behind one that failed ran");
    assert!(
        apart_ran,
        "a step that reads nothing of the failure did not run"
    );
}

#[test]
fn a_step_that_leaves_no_file_it_produces_fails() {
    let setting = scratch("unproduced");
    let tree = tree(
        &setting,
        "[maker]\nwhat = \"M\"\nproduces = { out = \"never-written\" }\nrun = [[\"true\"]]\n",
    );

    let performed = perform(&setting, &tree, &group(), &GivenValues::new());
    let _ = fs::remove_dir_all(&setting.root);

    assert_eq!(performed, Ok(false));
}

#[test]
fn a_run_of_steps_that_pass_passes() {
    let setting = setting();
    let tree = tree(
        &setting,
        "[first]\nwhat = \"F\"\nrun = [[\"true\"], [\"true\"]]\n[second]\nwhat = \"S\"\nrequires = [\".a.first\"]\nrun = [[\"true\"]]\n",
    );

    assert_eq!(
        perform(&setting, &tree, &group(), &GivenValues::new()),
        Ok(true)
    );
}

#[test]
fn a_write_leaves_its_file_holding_its_contents() {
    let setting = scratch("write");
    let tree = tree(
        &setting,
        "[writer]\nwhat = \"W\"\nrun = [{ write = \"deeper/written\", contents = \"held\" }]\n",
    );

    let performed = perform(&setting, &tree, &group(), &GivenValues::new());
    let held = fs::read_to_string(setting.root.join("deeper/written"));
    let _ = fs::remove_dir_all(&setting.root);

    assert_eq!(performed, Ok(true));
    assert_eq!(held.expect("the file is written"), "held");
}

/// A command runs where its `in` says, read from the setting's root, and a write lands under its own `in` where it states one and from the root where it does not, as every path a step states is read: here a shell that finds itself in `inner`, a write from the root and a write under `inner/deeper`.
#[test]
fn an_instruction_stands_where_its_in_says_and_at_the_root_otherwise() {
    let setting = scratch("in");
    fs::create_dir_all(setting.root.join("inner")).unwrap();
    let tree = tree(
        &setting,
        "[placed]\nwhat = \"P\"\nrun = [{ in = \"inner\", do = [\"sh\", \"-c\", 'test \"$(basename \"$PWD\")\" = inner'] }, { write = \"landing\", contents = \"held\" }, { in = \"inner/deeper\", write = \"under\", contents = \"under\" }]\n",
    );

    let performed = perform(&setting, &tree, &group(), &GivenValues::new());
    let held = fs::read_to_string(setting.root.join("landing"));
    let held_under = fs::read_to_string(setting.root.join("inner/deeper/under"));
    let _ = fs::remove_dir_all(&setting.root);

    assert_eq!(performed, Ok(true));
    assert_eq!(held.expect("the write lands from the root"), "held");
    assert_eq!(held_under.expect("the write lands under its `in`"), "under");
}

/// A step runs with the directory of each tool it names that is kept as a directory first on its `PATH`, so a launch inside the tool finds what ships beside it: here a shell that finds the first directory on its `PATH` to be the one holding the tool's executable.
#[test]
fn a_step_runs_with_its_tools_directories_first_on_its_path() {
    let setting = scratch("shelf");
    fs::create_dir_all(setting.downloads().join("tools/shelf-1.0/bin")).unwrap();
    let digest = "0".repeat(64);
    let tree = tree_in(
        &setting,
        &format!(
            r#"{TOP}[tools.shelf]
version = "1.0"
url.{HOST} = "https://example.org/shelf.tar.gz"
sha256.{HOST} = "{digest}"
path = "bin/shelf"
"#
        ),
        &[(
            "a",
            r#"what = "A"
[s]
what = "S"
run = [["sh", "-c", 'test "$(echo "$PATH" | cut -d: -f1)" = "$(dirname "$0")"', "{.tools.shelf}"]]
"#,
        )],
    )
    .unwrap();

    let outcome = perform(&setting, &tree, &group(), &GivenValues::new());

    fs::remove_dir_all(&setting.root).unwrap();
    assert_eq!(outcome, Ok(true));
}

/// A command's environment is set for it alone, beside what the run inherits: the command after it does not see it.
#[test]
fn a_command_s_environment_is_set_for_it_alone() {
    let setting = scratch("environment");
    let tree = tree(
        &setting,
        "[s]\nwhat = \"S\"\nrun = [\n    { env = { RUNNER_HELD = \"held\" }, do = [\"sh\", \"-c\", \"test \\\"$RUNNER_HELD\\\" = held\"] },\n    [\"sh\", \"-c\", \"test -z \\\"$RUNNER_HELD\\\"\"],\n]\n",
    );

    let performed = perform(&setting, &tree, &group(), &GivenValues::new());
    let _ = fs::remove_dir_all(&setting.root);

    assert_eq!(performed, Ok(true));
}

/// The path chooses the steps and a flag never does: a flag given keeps in the run every step it would hold without it, those that do not read it among them.
#[test]
fn a_flag_given_moves_no_step_out_of_the_run() {
    let setting = scratch("unchosen");
    let tree = tree(
        &setting,
        "only = { flag = \"Only\", else = [] }\n[reads]\nwhat = \"R\"\nrun = [[\"echo\", [\"{.a.only[]}\"]]]\n[apart]\nwhat = \"A\"\nrun = [{ write = \"apart\", contents = \"ran\" }]\n",
    );
    let given = GivenValues::from([(name("a.only"), vec!["x".to_string()])]);

    let performed = perform(&setting, &tree, &group(), &given);
    let apart_ran = setting.root.join("apart").exists();
    let _ = fs::remove_dir_all(&setting.root);

    assert_eq!(performed, Ok(true));
    assert!(apart_ran, "a flag given moved a step out of the run");
}

/// A flag a scheduled step reads, the run reaching it through a requirement, that nothing gives and that states no `else` refuses the run before its first step, naming the step: nothing runs.
#[test]
fn a_flag_a_scheduled_step_needs_and_nothing_gives_is_refused_before_the_first_step() {
    let setting = scratch("ungiven");
    let tree = tree(
        &setting,
        "needed = { flag = \"Needed\" }\n[first]\nwhat = \"F\"\nrun = [{ write = \"first\", contents = \"ran\" }]\n[reads]\nwhat = \"R\"\nrun = [[\"echo\", \"{.a.needed}\"]]\n[asked]\nwhat = \"A\"\nrequires = [\".a.first\", \".a.reads\"]\nrun = [[\"true\"]]\n",
    );

    let performed = perform(&setting, &tree, &name("a.asked"), &GivenValues::new());
    let first_ran = setting.root.join("first").exists();
    let _ = fs::remove_dir_all(&setting.root);

    assert_eq!(
        performed,
        Err("`a reads`: `.a.needed` was not given, and it states no `else`".to_string())
    );
    assert!(!first_ran, "a step ran before the run was refused");
}

/// A flag given twice where a scheduled step's string stands for one word of it refuses the run before its first step, where a list of it takes both.
#[test]
fn a_flag_given_twice_where_a_string_stands_for_one_word_is_refused_before_the_first_step() {
    let setting = scratch("doubled");
    let tree = tree(
        &setting,
        "only = { flag = \"Only\", else = [] }\n[first]\nwhat = \"F\"\nrun = [{ write = \"first\", contents = \"ran\" }]\n[listed]\nwhat = \"L\"\nrequires = [\".a.first\"]\nrun = [[\"echo\", [\"{.a.only[]}\"]]]\n[single]\nwhat = \"S\"\nrequires = [\".a.first\"]\nrun = [[\"echo\", \"{.a.only}\"]]\n",
    );
    let given = GivenValues::from([(name("a.only"), vec!["x".to_string(), "y".to_string()])]);

    let listed = perform(&setting, &tree, &name("a.listed"), &given);
    let single = perform(&setting, &tree, &name("a.single"), &given);
    let _ = fs::remove_dir_all(&setting.root);

    assert_eq!(listed, Ok(true));
    assert_eq!(
        single,
        Err(format!(
            "`a single`: {}",
            not_one_word(&Fill::Given(name("a.only")), 2)
        ))
    );
}

/// A step reading a command's output that printed nothing fails where the output states no `else`, rather than leaving its command out and passing, so the check of files a pattern no longer matches never passes.
#[test]
fn a_step_reading_an_output_that_printed_nothing_fails() {
    let setting = scratch("unprinted");
    let tree = tree(
        &setting,
        "files = { run = [\"true\"] }\n[s]\nwhat = \"S\"\nrun = [[\"true\", [\"{.a.files[]}\"]]]\n",
    );

    let performed = perform(&setting, &tree, &group(), &GivenValues::new());
    let _ = fs::remove_dir_all(&setting.root);

    assert_eq!(performed, Ok(false));
}

/// A write from a template, read from the root, leaves the template's text with each of its values filled and every other brace kept, a shell's `${HOME}` and `{ …; }` among them.
#[test]
fn a_write_from_a_template_fills_its_values() {
    let setting = scratch("template");
    fs::write(
        setting.root.join("page.in"),
        "v={.a.v} home=${HOME} f() { y; }\n",
    )
    .unwrap();
    let tree = tree(
        &setting,
        "v = \"held\"\n[w]\nwhat = \"W\"\nrun = [\n    { write = \"page.out\", template = \"page.in\" },\n]\n",
    );

    let performed = perform(&setting, &tree, &group(), &GivenValues::new());
    let held = fs::read_to_string(setting.root.join("page.out"));
    let _ = fs::remove_dir_all(&setting.root);

    assert_eq!(performed, Ok(true));
    assert_eq!(
        held.expect("the write lands"),
        "v=held home=${HOME} f() { y; }\n"
    );
}

/// A template joins a value's words as a string does, with what the brackets hold between each two.
#[test]
fn a_template_joins_a_value_s_words() {
    let setting = scratch("joined");
    fs::write(setting.root.join("page.in"), "all={.a.list[, ]}\n").unwrap();
    let tree = tree(
        &setting,
        "list = [\"x\", \"y\"]\n[w]\nwhat = \"W\"\nrun = [\n    { write = \"page.out\", template = \"page.in\" },\n]\n",
    );

    let performed = perform(&setting, &tree, &group(), &GivenValues::new());
    let held = fs::read_to_string(setting.root.join("page.out"));
    let _ = fs::remove_dir_all(&setting.root);

    assert_eq!(performed, Ok(true));
    assert_eq!(held.expect("the write lands"), "all=x, y\n");
}

/// A template is one string, so it refuses a list's mark and a value the files say is two words, as the files are read.
#[test]
fn a_template_refuses_a_mark_and_a_value_of_two_words() {
    let setting = scratch("unjoined");
    let refused = [
        ("{.a.list[]}", "a template is one string"),
        ("{.a.list}", "`{.a.list}` stands for one word, and `.a.list` is 2"),
    ]
    .map(|(written, reason)| {
        fs::write(setting.root.join("page.in"), written).unwrap();
        let refusal = tree_in(
            &setting,
            TOP,
            &[(
                "a",
                "what = \"A\"\nlist = [\"x\", \"y\"]\n[w]\nwhat = \"W\"\nrun = [{ write = \"page.out\", template = \"page.in\" }]\n",
            )],
        )
        .unwrap_err()
        .headline;
        (refusal, reason)
    });
    let _ = fs::remove_dir_all(&setting.root);

    for (refusal, reason) in refused {
        assert!(refusal.contains(reason), "{refusal}");
    }
}

/// Each step is handed when it began, not when the run did: a step before it may have written what a program the step has built reads.
#[test]
fn a_step_is_handed_when_it_began() {
    let setting = scratch("started");
    let step = |name: &str| {
        format!(
            "[{name}]\nwhat = \"S\"\nrun = [{{ write = \"{name}\", contents = \"{{!started}}\" }}, [\"sleep\", \"0.01\"]]\n"
        )
    };
    let tree = tree(&setting, &format!("{}{}", step("first"), step("second")));
    let nanoseconds = || {
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    };

    let before = nanoseconds();
    assert_eq!(
        perform(&setting, &tree, &group(), &GivenValues::new()),
        Ok(true)
    );
    let [first, second] = ["first", "second"].map(|name| {
        fs::read_to_string(setting.root.join(name))
            .unwrap()
            .parse::<u128>()
            .unwrap()
    });
    assert!(before <= first && first + 10_000_000 <= second && second <= nanoseconds());

    fs::remove_dir_all(&setting.root).unwrap();
}
