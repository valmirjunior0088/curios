//! What a step runs: commands and writes of a file whole, each held to the shape it takes.

use super::{test_support::*, *};

/// The refusal of the one step `s` of the file `a`, which runs `run` under a top declaring `variables`.
fn run_refused(variables: &str, run: &str) -> String {
    refused(&[(
        "a",
        &format!("what = \"A\"\n{variables}[s]\nwhat = \"S\"\nrun = {run}\n"),
    )])
}

/// A command written as a table carries the directory it runs in beside its words, and one written as a list runs at the root.
#[test]
fn a_command_carries_its_directory_where_it_is_a_table() {
    let tree = tree(&[(
        "a",
        "what = \"A\"\n[s]\nwhat = \"S\"\nrun = [[\"true\"], { in = \"tools/editor\", do = [\"build\", \"fmt\"] }]\n",
    )])
    .unwrap();

    let run = &tree.steps[0].run;
    assert!(matches!(
        run[0],
        Instruction::Command {
            directory: None,
            ..
        }
    ));
    let Instruction::Command {
        items, directory, ..
    } = &run[1]
    else {
        panic!("the second instruction is a command");
    };
    assert_eq!(
        directory.as_ref().map(Word::written).as_deref(),
        Some("tools/editor")
    );
    assert_eq!(items.len(), 2);
}

/// A command's table holds its items, its directory and its environment, and nothing else.
#[test]
fn a_command_table_holding_another_key_is_refused() {
    assert!(
        run_refused("", "[{ in = \"x\", do = [\"true\"], dir = \"y\" }]")
            .contains("`dir` is none of them")
    );
}

/// A command states its environment in `env`, each name's value one string in which braces stand for values as they do in any string, kept in the order written.
#[test]
fn a_command_states_its_environment_in_env() {
    let tree = tree(&[(
        "a",
        "what = \"A\"\n[s]\nwhat = \"S\"\nrun = [{ env = { PAGE = \"{!place}/page\", MODE = \"fast\" }, do = [\"node\"] }]\n",
    )])
    .unwrap();

    let Instruction::Command { env, .. } = &tree.steps[0].run[0] else {
        panic!("the step runs a command");
    };
    assert_eq!(
        env.iter()
            .map(|(name, value)| (name.as_str(), value.written()))
            .collect::<Vec<_>>(),
        [
            ("PAGE", "{!place}/page".to_string()),
            ("MODE", "fast".to_string())
        ]
    );
}

/// An environment is a table of names, each value one string, so another shape, a value that is no string and a list's mark are refused where they are written.
#[test]
fn an_environment_that_is_no_table_of_strings_is_refused() {
    for (env, reason) in [
        (
            "\"PAGE=x\"",
            "a command's `env` is a table of names and their values",
        ),
        ("{ PAGE = 1 }", "a word is a string"),
        ("{ PAGE = \"{.a.list[]}\" }", "stands in a list alone"),
    ] {
        let refusal = run_refused(
            "list = [\"x\"]\n",
            &format!("[{{ env = {env}, do = [\"true\"] }}]"),
        );
        assert!(refusal.contains(reason), "{env}: {refusal}");
    }
}

#[test]
fn a_write_names_its_file_and_what_it_holds_beside_the_commands() {
    let tree = tree(&[(
        "a",
        "what = \"A\"\nlanding = \"held\"\n[s]\nwhat = \"S\"\nrun = [[\"true\"], { write = \"{!place}/landing\", contents = \"{.a.landing}\" }]\n",
    )])
    .unwrap();

    let run = &tree.steps[0].run;
    assert!(matches!(run[0], Instruction::Command { .. }));
    let Instruction::Write { path, contents, .. } = &run[1] else {
        panic!("the second instruction is a write");
    };
    assert_eq!(
        path.0,
        [
            Piece::Value(Fill::Filled("place".to_string())),
            Piece::Text("/landing".to_string())
        ]
    );
    assert_eq!(
        contents.0,
        [Piece::Value(Fill::Variable(name("a.landing")))]
    );
}

#[test]
fn a_write_holds_its_file_and_its_contents_or_template_and_nothing_else() {
    assert!(
        run_refused("", "[{ write = \"a\", contents = \"b\", mode = \"x\" }]")
            .contains("`mode` is none of them")
    );
    assert!(
        run_refused("", "[{ write = \"a\" }]").contains("as its `contents` or as a `template`")
    );
    assert!(
        run_refused(
            "",
            "[{ write = \"a\", contents = \"b\", template = \"c\" }]"
        )
        .contains("one of the two")
    );
    assert!(run_refused("", "[{ contents = \"b\" }]").contains("names the file it writes"));
}

/// A write's name, contents and directory are each one string, so each holds `{.x}` as a string does, and a value the files say is two words is refused there as it is in a command.
#[test]
fn a_write_of_a_value_the_files_say_is_not_one_word_is_refused() {
    let list = "two = [\"x\", \"y\"]\n";

    for write in [
        "{ write = \"a\", contents = \"{.a.two}\" }",
        "{ write = \"{.a.two}\", contents = \"b\" }",
        "{ in = \"{.a.two}\", write = \"a\", contents = \"b\" }",
    ] {
        let refusal = run_refused(list, &format!("[{write}]"));
        assert!(
            refusal.contains("`{.a.two}` stands for one word, and `.a.two` is 2"),
            "{write}: {refusal}"
        );
    }
}

/// A flag is a short spelling, a long one, or one of each: two of a kind, a word with no dash, a dash with no name and a list of none are refused where they are written.
#[test]
fn a_flag_that_is_no_short_or_long_spelling_is_refused() {
    for flag in [
        "\"E\"",
        "\"---\"",
        "[]",
        "[\"-E\", \"-F\"]",
        "[\"--one\", \"--other\"]",
    ] {
        let variables = ["only.flag = ", flag, "\n"].concat();

        assert!(
            run_refused(&variables, "[\"echo\", \"{.a.only}\"]").contains("a flag is one spelling"),
            "{flag}"
        );
    }
}

#[test]
fn an_instruction_neither_a_command_nor_a_write_is_refused() {
    assert!(run_refused("", "[\"true\"]").contains("an instruction is a command"));
}
