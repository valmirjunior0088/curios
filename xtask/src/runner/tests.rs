//! What a run reports, from task files of the test's own whose commands are `true` and `false`, which every platform this crate builds for has, each run in a setting of the test's own.

use {
    super::*, crate::test_support::*, crate::tree::test_support::*, crate::*, curios_common::fill,
};

/// The tree whose file `a` holds `steps`, read in `setting`.
fn tree(setting: &Setting, steps: &str) -> Tree {
    tree_in(setting, TOP, &[("a", &format!("what = \"A\"\n{steps}"))]).unwrap()
}

fn group() -> Name {
    vec!["a".to_string()]
}

/// A step behind one that did not pass is not run, since what it reads is not there, and a step that reads nothing of the failure goes on: each writes a file where it runs, and the run hands back that not every step passed. Mutation-checked: with no step held back, `behind`'s file is written.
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

/// A command runs where its `in` says, read from the setting's root, and a write lands under its own `in` where it states one and from the root where it does not, as every path a step states is read: here a shell that finds itself in `inner`, a write from the root and a write under `inner/deeper`. Mutation-checked: with the command run at the root, the shell's `test` fails.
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
    let name = "shelf";
    fs::create_dir_all(setting.downloads().join("tools/shelf-1.0/bin")).unwrap();
    let digest = "0".repeat(64);
    let tree = tree_in(
        &setting,
        &fill!(
            r#"what = "The top"
[tools.${name}]
version = "1.0"
url.${HOST} = "https://example.org/${name}.tar.gz"
sha256.${HOST} = "${digest}"
path = "bin/${name}"
"#,
            name,
            HOST,
            digest
        ),
        &[(
            "a",
            &fill!(
                r#"what = "A"
[s]
what = "S"
run = [["sh", "-c", 'test "$(echo "$PATH" | cut -d: -f1)" = "$(dirname "$0")"', "{.tools.${name}}"]]
"#,
                name
            ),
        )],
    )
    .unwrap();

    let outcome = perform(&setting, &tree, &group(), &GivenValues::new());

    fs::remove_dir_all(&setting.root).unwrap();
    assert_eq!(outcome, Ok(true));
}

/// A write from a template, read from the root, leaves the template's text with each of its values filled and every other brace kept, a shell's `${HOME}` and `{ …; }` among them. Mutation-checked: with each value read as the setting's first filled value, the variable's value is not written.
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
