//! The words of a command: a string is one word, a list is written once for each word of the value it marks, and a value is a list of words, its `else` standing where it comes to none.

use super::{test_support::*, *};

/// The refusal of the one step `s` of the file `a`, whose top declares `values`, and which runs `command`.
fn command_refused(values: &str, command: &str) -> String {
    refused(&[(
        "a",
        &format!("what = \"A\"\n{values}\n[s]\nwhat = \"S\"\nrun = [{command}]\n"),
    )])
}

/// The one command of the one step `s` of the file `a`, whose top declares `values`.
fn items_of(values: &str, command: &str) -> Vec<Item> {
    let tree = tree(&[(
        "a",
        &format!("what = \"A\"\n{values}\n[s]\nwhat = \"S\"\nrun = [{command}]\n"),
    )])
    .unwrap();
    let Instruction::Command { items, .. } = &tree.steps[0].run[0] else {
        panic!("the step runs a command");
    };

    items.clone()
}

/// A list holds the value it marks once, however many times it marks it, and each of its strings is the words around the places it marks, so a string that marks nothing is one word.
#[test]
fn a_list_holds_the_value_it_marks_and_the_words_around_each_mark() {
    let items = items_of(
        "list = [\"x\", \"y\"]",
        "[\"echo\", [\"--package\", \"{.a.list[]}\", \"{.a.list[]}.d\"]]",
    );

    let text = |text: &str| Word(vec![Piece::Text(text.to_string())]);
    assert_eq!(
        items[1],
        Item::Each {
            value: Fill::Variable(name("a.list")),
            words: vec![
                Marked {
                    around: vec![text("--package")]
                },
                Marked {
                    around: vec![Word(Vec::new()), Word(Vec::new())]
                },
                Marked {
                    around: vec![Word(Vec::new()), text(".d")]
                },
            ],
        }
    );
}

/// A command is said as its task file writes it, a list in brackets and its value marked where it stands, and a control character as a TOML string escapes it, so a row stays one line.
#[test]
fn a_list_and_a_join_are_written_as_their_task_file_writes_them() {
    let items = items_of(
        "list = [\"x\", \"y\"]",
        "[\"echo\", [\"--package\", \"{.a.list[]}\"], \"{.a.list[\\u001F]}\", \"{.a.list[\\t]}\"]",
    );

    assert_eq!(
        items.iter().map(Item::written).collect::<Vec<_>>(),
        [
            "echo",
            "[--package {.a.list[]}]",
            "{.a.list[\\u001F]}",
            "{.a.list[\\t]}"
        ]
    );
}

/// A list is written once for each word of one value, so one that marks none, or marks two, has no count to be written by.
#[test]
fn a_list_that_marks_no_value_or_two_is_refused() {
    let values = "list = [\"x\", \"y\"]\nother = [\"z\"]";

    for list in ["[\"-p\"]", "[]"] {
        let refusal = command_refused(values, &format!("[\"echo\", {list}]"));
        assert!(
            refusal.contains("the value it marks, `{.x[]}`, and this one marks none"),
            "{list}: {refusal}"
        );
    }
    assert!(
        command_refused(values, "[\"echo\", [\"{.a.list[]}\", \"{.a.other[]}\"]]")
            .contains("marks `{.a.list[]}` and `{.a.other[]}`")
    );
}

/// A list holds strings alone: nothing nested, so a command is never more than one level of repetition.
#[test]
fn a_list_holding_other_than_strings_is_refused() {
    for list in ["[\"{.a.list[]}\", [\"y\"]]", "[\"{.a.list[]}\", 1]"] {
        let refusal = command_refused("list = [\"x\"]", &format!("[\"echo\", {list}]"));
        assert!(
            refusal.contains("a list in a command holds strings, and nothing nested"),
            "{list}: {refusal}"
        );
    }
}

/// A mark says what a list is written once for, so outside a list, where nothing is repeated, it is refused, in a command's string, a write's and a directory alike.
#[test]
fn a_mark_outside_a_list_is_refused() {
    for command in [
        "[\"echo\", \"{.a.list[]}\"]",
        "{ in = \"{.a.list[]}\", do = [\"echo\"] }",
        "{ write = \"out\", contents = \"{.a.list[]}\" }",
    ] {
        let refusal = command_refused("list = [\"x\", \"y\"]", command);
        assert!(
            refusal.contains("`{.a.list[]}` marks the value a list is written once for each word of, and stands in a list alone"),
            "{command}: {refusal}"
        );
    }
}

/// Where a string writes `{.x}`, `x` is exactly one word, so a value the files say is any other number is refused as they are read, beside text or alone.
#[test]
fn a_value_the_files_say_is_not_one_word_is_refused_in_a_string() {
    for word in ["{.a.list}", "--{.a.list}"] {
        let refusal = command_refused("list = [\"x\", \"y\"]", &format!("[\"echo\", \"{word}\"]"));
        assert!(
            refusal.contains("`{.a.list}` stands for one word, and `.a.list` is 2"),
            "{word}: {refusal}"
        );
    }
}

/// A command's output and a flag are as many words as the run makes them, so the reader takes either in a string, beside text too, and leaves the count to the run.
#[test]
fn a_value_the_files_do_not_count_stands_in_a_string() {
    let items = items_of(
        "files = { run = [\"ls\"] }\nonly = { flag = \"Only\" }",
        "[\"echo\", \"--files={.a.files}\", \"{.a.only}\"]",
    );

    assert_eq!(items[2], alone(Fill::Given(name("a.only"))));
}

/// Braces close where their brackets do, so a bracket left open is refused rather than read as part of a name.
#[test]
fn a_bracket_left_open_in_braces_is_refused() {
    assert!(
        command_refused("list = [\"x\"]", "[\"echo\", \"{.a.list[,}\"]")
            .contains("opens a bracket that does not close where the braces do")
    );
}

/// A value written as words holds at least one, since none is what an `else` states of a value that may come to none.
#[test]
fn a_variable_of_no_words_is_refused() {
    assert!(
        command_refused("list = []", "[\"echo\"]")
            .contains("a variable written as words holds at least one")
    );
}

/// An `else` is words, a string or a list of them, and only a command's output and a flag state one, since only they may come to none.
#[test]
fn an_else_is_words_of_an_output_or_a_flag() {
    for values in [
        "files = { run = [\"ls\"], else = 1 }",
        "only = { flag = \"Only\", else = { x = \"y\" } }",
    ] {
        let refusal = command_refused(values, "[\"echo\"]");
        assert!(
            refusal.contains("`else` is words: a string, or a list of them"),
            "{values}: {refusal}"
        );
    }
    assert!(
        command_refused(
            "edition = { read = \"Cargo.toml\", key = \"edition\", else = [] }",
            "[\"echo\"]"
        )
        .contains("`else` is no key of this variable")
    );
}

/// A list whose first string is a switch's mark, `{.x?}`, holds the strings after it and is written whole or not at all, its mark said where the task file writes it.
#[test]
fn a_list_marked_with_a_switch_holds_the_strings_after_its_mark() {
    let items = items_of(
        "fast.switch = \"Fast\"\nlist = [\"x\", \"y\"]",
        "[\"echo\", [\"{.a.fast?}\", \"--release\", \"{.a.list[,]}\"]]",
    );

    let Item::Each { value, words } = &items[1] else {
        panic!("the command's second item is a list");
    };
    assert_eq!(value, &Fill::Switch(name("a.fast")));
    assert_eq!(words.len(), 2);
    assert_eq!(items[1].written(), "[{.a.fast?} --release {.a.list[,]}]");
}

/// A switch's mark is the first string of the list or the command it marks and all that string holds, so it is refused anywhere else, in a write and a directory too.
#[test]
fn a_switch_s_mark_that_is_not_the_first_string_alone_is_refused() {
    for command in [
        "[\"echo\", \"{.a.fast?}\"]",
        "[\"echo\", [\"--release\", \"{.a.fast?}\"]]",
        "[\"echo\", [\"--release={.a.fast?}\"]]",
        "[\"{.a.fast?}echo\"]",
        "[\"{.a.fast?}\", \"echo\", \"{.a.fast?}\"]",
        "{ in = \"{.a.fast?}\", do = [\"echo\"] }",
        "{ write = \"out\", contents = \"{.a.fast?}\" }",
    ] {
        let refusal = command_refused("fast.switch = \"Fast\"", command);
        assert!(
            refusal.contains("`{.a.fast?}` marks what is written only where `--fast` is given, and is the first string of the list or the command it marks, with nothing beside it"),
            "{command}: {refusal}"
        );
    }
}

/// A list or a command marked with a switch holds something for it to write, and a list is marked once, with a switch or with a value.
#[test]
fn a_switch_s_mark_over_nothing_or_beside_another_mark_is_refused() {
    let values = "fast.switch = \"Fast\"\nlist = [\"x\", \"y\"]";

    for command in ["[\"{.a.fast?}\"]", "[\"echo\", [\"{.a.fast?}\"]]"] {
        let refusal = command_refused(values, command);
        assert!(
            refusal.contains("holds what is written where it is given, and this one holds nothing"),
            "{command}: {refusal}"
        );
    }
    let refusal = command_refused(values, "[\"echo\", [\"{.a.fast?}\", \"{.a.list[]}\"]]");
    assert!(
        refusal
            .contains("a list is marked once, and this one marks `{.a.fast?}` and `{.a.list[]}`"),
        "{refusal}"
    );
}

/// A switch has no value for braces to stand for, and only a switch is asked whether it is given.
#[test]
fn a_switch_read_as_a_value_and_a_value_asked_for_as_a_switch_are_refused() {
    let values =
        "fast.switch = \"Fast\"\nlist = [\"x\", \"y\"]\nonly = { flag = \"Only\", else = [] }";

    for item in ["\"{.a.fast}\"", "\"{.a.fast[, ]}\"", "[\"{.a.fast[]}\"]"] {
        let refusal = command_refused(values, &format!("[\"echo\", {item}]"));
        assert!(
            refusal.contains("`.a.fast` is a switch, which has no value"),
            "{item}: {refusal}"
        );
    }
    for value in [".a.list", ".a.only", "!place"] {
        let refusal = command_refused(values, &format!("[\"{{{value}?}}\", \"echo\"]"));
        assert!(
            refusal.contains(&format!("`{value}` is no switch")),
            "{value}: {refusal}"
        );
    }
}
