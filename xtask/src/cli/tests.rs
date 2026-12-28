//! What the command line a tree reads as accepts, over task files of the tests' own.

use {super::*, crate::test_support::*, crate::tree::test_support::*, crate::*};

/// A subject holding a group, a step beside it, and a flag one step of the group takes.
const SUBJECT: (&str, &str) = (
    "a",
    r#"
what = "A"
filterset.flag = "Run only what the filterset selects"
filterset.else = []

[lint]
what = "Lint"

[lint.clippy]
what = "Clippy"
run = [["true"]]

[test]
what = "Test"

[test.suite]
what = "Suite"
run = [["true", ["{.a.filterset[]}"]]]

[build]
what = "Build"
run = [["true"]]
"#,
);

fn parsed(words: &[&str]) -> Result<Asked, clap::Error> {
    let tree = tree(&[SUBJECT]).unwrap();

    command(&setting(), &tree)
        .try_get_matches_from(["run"].into_iter().chain(words.iter().copied()))
        .map(|matches| asked(&tree, &matches))
}

/// The command line is named and versioned as its setting states, in its usage and its version alike.
#[test]
fn the_command_line_is_named_and_versioned_as_its_setting_states() {
    let tree = tree(&[SUBJECT]).unwrap();
    let setting = Setting {
        name: "make it".to_string(),
        version: "7.1.2".to_string(),
        ..setting()
    };
    let mut command = command(&setting, &tree);

    assert_eq!(command.render_version(), "make it 7.1.2\n");
    assert!(
        command
            .render_usage()
            .to_string()
            .starts_with("Usage: make it <COMMAND>"),
        "{}",
        command.render_usage()
    );
}

#[test]
fn a_path_names_a_task_at_any_depth() {
    for path in ["a", "a lint", "a lint clippy", "a build"] {
        assert_eq!(
            parsed(&path.split(' ').collect::<Vec<_>>()).unwrap(),
            Asked {
                name: path.split(' ').map(str::to_string).collect(),
                given: GivenValues::new()
            }
        );
    }
}

/// An action a subject lacks is the parser's own error rather than a refusal written here.
#[test]
fn a_path_the_tree_does_not_hold_is_refused() {
    assert!(parsed(&["a", "bundle"]).is_err());
    assert!(parsed(&["b"]).is_err());
}

/// A flag is taken by the step whose commands read it, spelled `--` and its name, and by no group holding that step, so the path alone chooses the steps; a step that reads none takes none, and no flag has a short form.
#[test]
fn a_flag_is_taken_by_the_step_that_reads_it_and_by_no_group() {
    assert_eq!(
        parsed(&["a", "test", "suite", "--filterset", "test(~cli)"]).unwrap(),
        Asked {
            name: vec!["a".to_string(), "test".to_string(), "suite".to_string()],
            given: [(name("a.filterset"), vec!["test(~cli)".to_string()])]
                .into_iter()
                .collect(),
        }
    );
    for refused in [
        &["a", "test", "--filterset", "test(~cli)"][..],
        &["a", "--filterset", "test(~cli)"],
        &["a", "lint", "clippy", "--filterset", "test(~cli)"],
        &["a", "test", "suite", "-E", "test(~cli)"],
    ] {
        assert!(parsed(refused).is_err(), "{refused:?}");
    }
}

/// A flag given more than once is gathered each time, in the order given, so a run hands every value on.
#[test]
fn a_flag_given_twice_is_gathered_twice() {
    assert_eq!(
        parsed(&[
            "a",
            "test",
            "suite",
            "--filterset",
            "test(~a)",
            "--filterset",
            "test(~b)"
        ])
        .unwrap(),
        Asked {
            name: vec!["a".to_string(), "test".to_string(), "suite".to_string()],
            given: [(
                name("a.filterset"),
                vec!["test(~a)".to_string(), "test(~b)".to_string()]
            )]
            .into_iter()
            .collect(),
        }
    );
}

/// A flag that states no `else` is required, and the command line takes no positional argument: it refuses the flag missing, with its usage, before anything runs, and a word standing where a value would.
#[test]
fn a_flag_stating_no_else_is_required_and_no_word_stands_for_it() {
    let tree = tree(&[(
        "a",
        "what = \"A\"\nneeded.flag = \"Needed\"\n[s]\nwhat = \"S\"\nrun = [[\"true\", \"{.a.needed}\"]]\n",
    )])
    .unwrap();
    let parsed = |words: &[&str]| {
        command(&setting(), &tree)
            .try_get_matches_from(["run"].into_iter().chain(words.iter().copied()))
            .map(|matches| asked(&tree, &matches))
    };

    assert!(
        parsed(&["a", "s"]).is_err(),
        "a required flag left out was taken"
    );
    assert!(
        parsed(&["a", "s", "given"]).is_err(),
        "a positional word was taken"
    );
    assert_eq!(
        parsed(&["a", "s", "--needed", "given"]).unwrap().given,
        GivenValues::from([(
            vec!["a".to_string(), "needed".to_string()],
            vec!["given".to_string()]
        )])
    );
}

/// A switch is given by its name with no value, once, to the step it marks something of and to no other, and may always be left out.
#[test]
fn a_switch_is_given_once_with_no_value() {
    let tree = tree(&[(
        "a",
        "what = \"A\"\nfast.switch = \"Fast\"\n[s]\nwhat = \"S\"\nrun = [[\"true\"], [\"{.a.fast?}\", \"echo\"]]\n[t]\nwhat = \"T\"\nrun = [[\"true\"]]\n",
    )])
    .unwrap();
    let parsed = |words: &[&str]| {
        command(&setting(), &tree)
            .try_get_matches_from(["run"].into_iter().chain(words.iter().copied()))
            .map(|matches| asked(&tree, &matches))
    };

    assert_eq!(parsed(&["a", "s"]).unwrap().given, GivenValues::new());
    assert_eq!(
        parsed(&["a", "s", "--fast"]).unwrap().given,
        GivenValues::from([(name("a.fast"), Vec::new())])
    );
    for refused in [
        &["a", "s", "--fast", "--fast"][..],
        &["a", "s", "--fast=yes"],
        &["a", "s", "--fast", "yes"],
        &["a", "t", "--fast"],
        &["a", "--fast"],
    ] {
        assert!(parsed(refused).is_err(), "{refused:?} was taken");
    }
}
