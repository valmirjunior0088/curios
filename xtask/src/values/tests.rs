//! What braces stand for in a run, each from task files of the test's own.

use {super::*, crate::test_support::*, crate::tree::test_support::*, crate::*};

/// The one step of the file `a`, whose top is `top` and whose step runs `command`, under a top holding nothing of its own.
fn step(top: &str, command: &str) -> Tree {
    tree(&[(
        "a",
        &format!("what = \"A\"\n{top}\n[s]\nwhat = \"S\"\nrun = [{command}]\n"),
    )])
    .unwrap()
}

/// The words the step's one command is under `given`, or why the step fails.
fn words(tree: &Tree, given: &[(&str, &str)]) -> Result<Vec<String>, String> {
    let mut gathered = GivenValues::new();
    for (name, value) in given {
        gathered
            .entry(name.split('.').map(str::to_string).collect())
            .or_default()
            .push(value.to_string());
    }
    let given = gathered;

    let Instruction::Command { items, .. } = &tree.steps[0].run[0] else {
        panic!("the step runs a command");
    };

    Values::new(&setting(), tree, &given).command(items)
}

/// A list in a command is written once for each word of the value it marks, whether the mark is a word of its own or stands inside one, so an option is repeated before each value or around it.
#[test]
fn a_list_is_written_once_for_each_word_of_the_value_it_marks() {
    let list = "list = [\"x\", \"y\"]";

    assert_eq!(
        words(&step(list, "[\"echo\", [\"{.a.list[]}\"], \"z\"]"), &[]).unwrap(),
        ["echo", "x", "y", "z"]
    );
    assert_eq!(
        words(&step(list, "[\"echo\", [\"-p\", \"{.a.list[]}\"]]"), &[]).unwrap(),
        ["echo", "-p", "x", "-p", "y"]
    );
    assert_eq!(
        words(&step(list, "[\"echo\", [\"--package={.a.list[]}\"]]"), &[]).unwrap(),
        ["echo", "--package=x", "--package=y"]
    );
}

/// A list may name its value more than once, and other values beside it as a string does, each standing for the same words each time.
#[test]
fn a_list_names_its_value_again_and_others_beside_it() {
    let tree = step(
        "list = [\"x\", \"y\"]\nname = \"n\"",
        "[\"echo\", [\"{.a.list[]}\", \"{.a.name}/{.a.list[]}.{.a.list[]}\", \"{.a.list[,]}\"]]",
    );

    assert_eq!(
        words(&tree, &[]).unwrap(),
        ["echo", "x", "n/x.x", "x,y", "y", "n/y.y", "x,y"]
    );
}

/// A join is every word of its value with what its brackets hold between each two, in one word beside the text around it, and none where the value is no word.
#[test]
fn a_join_is_every_word_of_its_value_with_the_text_between() {
    let tree = step(
        "only = { flag = \"Only\", else = [] }",
        "[\"echo\", \"--all={.a.only[, ]}.\"]",
    );

    assert_eq!(words(&tree, &[]).unwrap(), ["echo", "--all=."]);
    assert_eq!(
        words(&tree, &[("a.only", "x"), ("a.only", "y z")]).unwrap(),
        ["echo", "--all=x, y z."]
    );
}

/// A word given with a space in it stays one word wherever it stands, since a value's words are what was given and nothing splits them.
#[test]
fn a_value_with_a_space_stays_one_word() {
    let tree = step(
        "only = { flag = \"Only\", else = [] }",
        "[\"echo\", [\"-E\", \"{.a.only[]}\"], \"{.a.only}\"]",
    );

    assert_eq!(
        words(&tree, &[("a.only", "a b")]).unwrap(),
        ["echo", "-E", "a b", "a b"]
    );
}

/// Where `{.x}` stands, `x` is exactly one word: a value the files cannot count is held to that as the run fills it, so a flag given twice or not at all fails the step.
#[test]
fn a_string_s_value_that_comes_to_other_than_one_word_fails_its_step() {
    let tree = step(
        "only = { flag = \"Only\", else = [] }",
        "[\"echo\", \"--only={.a.only}\"]",
    );

    assert_eq!(
        words(&tree, &[("a.only", "x")]).unwrap(),
        ["echo", "--only=x"]
    );
    for given in [&[][..], &[("a.only", "x"), ("a.only", "y")][..]] {
        assert!(
            words(&tree, given)
                .unwrap_err()
                .starts_with("`{.a.only}` stands for one word, and `.a.only` is "),
            "{given:?}"
        );
    }
}

#[test]
fn a_string_sits_inside_a_word_beside_text() {
    let tree = step("name = \"x\"", "[\"echo\", \"--{.a.name}=1\"]");

    assert_eq!(words(&tree, &[]).unwrap(), ["echo", "--x=1"]);
}

/// A variable's word may hold what the runner fills, filled where a step reads it, so two steps reading one variable are handed one value.
#[test]
fn a_variables_word_holds_what_the_runner_fills() {
    let tree = step("at = \"--target={!platform}\"", "[\"echo\", \"{.a.at}\"]");

    assert_eq!(
        words(&tree, &[]).unwrap(),
        ["echo", "--target=test-platform"]
    );
}

/// A flag stands for the values given and nothing of its own, its spelling none of them, so the step says what option each is handed as; where none is given it stands for its `else`.
#[test]
fn a_flag_is_the_values_given_and_its_else_where_none_is() {
    let tree = step(
        "only = { flag = \"Only\", else = [\"all()\"] }",
        "[\"echo\", [\"-E\", \"{.a.only[]}\"]]",
    );

    assert_eq!(words(&tree, &[]).unwrap(), ["echo", "-E", "all()"]);
    assert_eq!(
        words(&tree, &[("a.only", "test(~x)")]).unwrap(),
        ["echo", "-E", "test(~x)"]
    );
}

/// A flag given more than once is handed on each time, in the order given, so a command that takes several, as a test runner takes several packages, is handed every one: whether it takes more than one is the command's to say.
#[test]
fn a_flag_given_twice_is_handed_on_twice() {
    let tree = step(
        "package = { flag = \"Packages\", else = [] }",
        "[\"echo\", [\"--package\", \"{.a.package[]}\"]]",
    );

    assert_eq!(
        words(&tree, &[("a.package", "first"), ("a.package", "second")]).unwrap(),
        ["echo", "--package", "first", "--package", "second"]
    );
    assert_eq!(words(&tree, &[]).unwrap(), ["echo"]);
}

/// A flag the command line did not give and that states no `else` fails the step that reads it, rather than leaving its words out of a command that would then do something else.
#[test]
fn a_flag_not_given_with_no_else_fails_its_step() {
    let tree = step(
        "only = { flag = \"Only\" }",
        "[\"echo\", [\"-E\", \"{.a.only[]}\"]]",
    );

    assert_eq!(
        words(&tree, &[]),
        Err("`.a.only` was not given, and it states no `else`".to_string())
    );
}

/// A command's output that printed nothing fails the step that reads it unless it states an `else`, so a pattern that matches no file never turns the check of those files into a pass: `else = []` says that none is fine.
#[test]
fn an_output_that_printed_nothing_fails_its_step_unless_it_states_an_else() {
    let command = "[\"echo\", [\"{.a.files[]}\"], \"end\"]";

    assert_eq!(
        words(&step("files = { run = [\"true\"] }", command), &[]),
        Err(
            "`.a.files` is what `true` prints, which printed nothing, and it states no `else`"
                .to_string()
        )
    );
    assert_eq!(
        words(
            &step("files = { run = [\"true\"], else = [] }", command),
            &[]
        )
        .unwrap(),
        ["echo", "end"]
    );
    assert_eq!(
        words(
            &step("files = { run = [\"true\"], else = \"none\" }", command),
            &[]
        )
        .unwrap(),
        ["echo", "none", "end"]
    );
    assert_eq!(
        words(&step("files = { run = [\"echo\", \"one\"] }", command), &[]).unwrap(),
        ["echo", "one", "end"]
    );
}

#[test]
fn a_produced_file_is_its_path_from_the_root() {
    let tree = tree(&[(
        "a",
        "what = \"A\"\n[s]\nwhat = \"S\"\nproduces = { out = \"some/{!platform}.d\" }\nrun = [[\"touch\", \"{.a.s.produces.out}\"]]\n",
    )])
    .unwrap();

    assert_eq!(
        words(&tree, &[]).unwrap(),
        [
            "touch".to_string(),
            setting()
                .root
                .join("some/test-platform.d")
                .to_string_lossy()
                .into_owned()
        ]
    );
}

/// A variable's command is launched as a step's is, so a program it names that is not there is refused, naming the variable and the program.
#[test]
fn a_variables_command_naming_a_missing_program_is_refused_naming_both() {
    let tree = tree(&[(
        "a",
        "what = \"A\"\nlisted.run = [\"no-such-lister\"]\n[s]\nwhat = \"S\"\nrun = [[\"echo\", \"{.a.listed}\"]]\n",
    )])
    .unwrap();
    let Instruction::Command { items, .. } = &tree.steps[0].run[0] else {
        panic!("the step runs a command");
    };

    let refusal = Values::new(&setting(), &tree, &GivenValues::new())
        .command(items)
        .unwrap_err();
    assert!(
        refusal
            .starts_with("`.a.listed` is what `no-such-lister` prints: cannot run no-such-lister:"),
        "{refusal}"
    );
}

/// The file `contents` makes, in a directory of its own named for `test`, by its absolute path, which a step reads from the root as it stands.
fn manifest(test: &str, contents: &str) -> std::path::PathBuf {
    let directory = std::env::temp_dir().join(format!("runner-{test}-{}", std::process::id()));
    std::fs::create_dir_all(&directory).unwrap();
    let path = directory.join("manifest.toml");
    std::fs::write(&path, contents).unwrap();

    path
}

#[test]
fn a_key_of_a_file_stands_for_the_string_it_holds() {
    let path = manifest("read", "[release]\nedition = \"2024\"\n");
    let tree = step(
        &format!(
            "edition = {{ read = \"{}\", key = \"release.edition\" }}",
            path.display()
        ),
        "[\"format\", \"--edition={.a.edition}\"]",
    );

    let read = words(&tree, &[]);
    let _ = std::fs::remove_dir_all(path.parent().expect("the file is in a directory"));
    assert_eq!(read.unwrap(), ["format", "--edition=2024"]);
}

/// A key the file does not hold, or holds as something other than a string, is refused, naming the variable, the file and the key.
#[test]
fn a_key_a_file_does_not_hold_as_a_string_is_refused_naming_both() {
    let path = manifest("unread", "[release]\nedition = 2024\n");
    let refusal = |key: &str| {
        let tree = step(
            &format!(
                "edition = {{ read = \"{}\", key = \"{key}\" }}",
                path.display()
            ),
            "[\"format\", \"{.a.edition}\"]",
        );
        let Instruction::Command { items, .. } = &tree.steps[0].run[0] else {
            panic!("the step runs a command");
        };

        Values::new(&setting(), &tree, &GivenValues::new())
            .command(items)
            .unwrap_err()
    };

    let keys = ["release.edition", "edition"];
    let refused = keys.map(refusal);
    let _ = std::fs::remove_dir_all(path.parent().expect("the file is in a directory"));
    for (refusal, key) in refused.iter().zip(keys) {
        assert_eq!(
            refusal,
            &format!(
                "`.a.edition` is what `{}` holds at `{key}`: no string stands there",
                path.display()
            )
        );
    }
}

// Data stands for the directory it is kept as, under its name and version: with the runner's own where a step's command reads it, and in the directory of kept things of the directory its table names where that one's build reads it.
#[test]
fn data_stands_for_its_kept_directory() {
    let tree = tree_in(
        &setting(),
        "what = \"The top\"\nconfig.download_timeout = 60\nconfig.download_retries = 2\n[data.cases]\nversion = \"abc\"\nurl = \"https://example.invalid/abc.tar.gz\"\npath = \"cases\"\nsha256 = \"0000000000000000000000000000000000000000000000000000000000000000\"\n[data.tables]\nversion = \"7.0\"\nurl = \"https://example.invalid/ucd\"\nfiles = [\"one.txt\"]\nsha256 = \"0000000000000000000000000000000000000000000000000000000000000000\"\nbeside = \"reader\"\n",
        &[(
            "a",
            "what = \"A\"\n[s]\nwhat = \"S\"\nrun = [[\"ls\", \"{.data.cases}\", \"{.data.tables}\"]]\n",
        )],
    )
    .unwrap();
    let root = setting().root;

    assert_eq!(
        words(&tree, &[]).unwrap(),
        [
            "ls".to_string(),
            root.join("runner/.kept/data/cases-abc")
                .to_string_lossy()
                .into_owned(),
            root.join("reader/.kept/tables-7.0")
                .to_string_lossy()
                .into_owned()
        ]
    );
}

/// A list marked with a switch is written whole where that is given and is no word where it is not, and the mark is a word of neither.
#[test]
fn a_list_marked_with_a_switch_is_written_only_where_that_is_given() {
    let tree = step(
        "fast.switch = \"Fast\"",
        "[\"echo\", [\"{.a.fast?}\", \"--release\", \"-q\"], \"z\"]",
    );

    assert_eq!(words(&tree, &[]).unwrap(), ["echo", "z"]);
    let Instruction::Command { items, .. } = &tree.steps[0].run[0] else {
        panic!("the step runs a command");
    };
    assert_eq!(
        Values::new(
            &setting(),
            &tree,
            &GivenValues::from([(name("a.fast"), Vec::new())])
        )
        .command(items)
        .unwrap(),
        ["echo", "--release", "-q", "z"]
    );
}
