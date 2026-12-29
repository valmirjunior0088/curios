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

/// A flag is declared by its help, `flag`, and what it stands for where none is given, `else`, and spelled as its name: no key states its spelling.
#[test]
fn a_flag_is_its_help_and_its_else() {
    let tree = tree(&[(
        "a",
        "what = \"A\"\nonly = { flag = \"Run only these\", else = [\"all()\"] }\n[s]\nwhat = \"S\"\nrun = [[\"echo\", [\"{.a.only[]}\"]]]\n",
    )])
    .unwrap();

    let Given { help, else_ } = &tree.given[&name("a.only")];
    assert_eq!(help, "Run only these");
    assert_eq!(
        else_
            .iter()
            .flatten()
            .map(Word::written)
            .collect::<Vec<_>>(),
        ["all()"]
    );
}

/// A flag holds its help and its `else`, and another key of a value's is refused where it is written, as a help that is no string is.
#[test]
fn a_flag_holding_another_key_or_a_help_that_is_no_string_is_refused() {
    for (flag, reason) in [
        (
            "{ flag = \"Only\", run = [\"ls\"] }",
            "and `run` is neither",
        ),
        ("{ flag = [\"-E\"] }", "`flag` is a string"),
    ] {
        let refusal = run_refused(&format!("only = {flag}\n"), "[[\"echo\", \"{.a.only}\"]]");
        assert!(refusal.contains(reason), "{flag}: {refusal}");
    }
}

/// A flag is spelled as its name, so one named `help`, which the command line's own `--help` is, is refused where it is declared.
#[test]
fn a_flag_named_help_is_refused() {
    assert!(
        run_refused(
            "help = { flag = \"Help\" }\n",
            "[[\"echo\", \"{.a.help}\"]]"
        )
        .contains("`--help` is the command line's own")
    );
}

/// Two flags of one name in two files are two flags, each declared where it is read; a step reading both could not tell them apart on its command line, so it is refused as the files are read.
#[test]
fn a_step_reading_two_flags_of_one_spelling_is_refused() {
    let refusal = refused(&[
        (
            "a",
            "what = \"A\"\npackage = { flag = \"P\", else = [] }\n[s]\nwhat = \"S\"\nrun = [[\"echo\", [\"{.a.package[]}\"], [\"{.b.package[]}\"]]]\n",
        ),
        (
            "b",
            "what = \"B\"\npackage = { flag = \"P\", else = [] }\n[t]\nwhat = \"T\"\nrun = [[\"echo\", [\"{.b.package[]}\"]]]\n",
        ),
    ]);

    assert!(
        refusal.contains("`.a.package` and `.b.package` are both `--package`"),
        "{refusal}"
    );
}

#[test]
fn an_instruction_neither_a_command_nor_a_write_is_refused() {
    assert!(run_refused("", "[\"true\"]").contains("an instruction is a command"));
}

/// A switch is declared by its help alone, and is spelled as its name, so `--help` is refused for one as for a flag.
#[test]
fn a_switch_is_its_help_and_nothing_else() {
    let tree = tree(&[(
        "a",
        "what = \"A\"\nfast.switch = \"Skip the slow half\"\n[s]\nwhat = \"S\"\nrun = [[\"echo\", [\"{.a.fast?}\", \"--fast\"]]]\n",
    )])
    .unwrap();
    assert_eq!(tree.switches[&name("a.fast")], "Skip the slow half");

    for (declared, reason) in [
        (
            "fast = { switch = \"Fast\", else = [] }\n",
            "and `else` is not it",
        ),
        ("fast = { switch = true }\n", "`switch` is a string"),
        (
            "help = { switch = \"Help\" }\n",
            "`--help` is the command line's own",
        ),
    ] {
        let refusal = run_refused(declared, "[[\"echo\"]]");
        assert!(refusal.contains(reason), "{declared}: {refusal}");
    }
}

/// A name a command sets in its environment is taken as it is written, so one with a brace, which nothing fills, is refused.
#[test]
fn a_name_of_the_environment_holds_no_brace() {
    let refusal = run_refused(
        "x = \"X\"\n",
        "[{ env = { \"{.a.x}\" = \"y\" }, do = [\"true\"] }]",
    );

    assert!(refusal.contains("where no brace is filled"), "{refusal}");
}

/// The file a value is read from is a path taken as it is written, so one with a brace is refused as the files are read and not looked for as the step runs.
#[test]
fn a_file_a_value_is_read_from_holds_no_brace() {
    let refusal = refused(&[(
        "a",
        "what = \"A\"\nx = { read = \"{.a}/Cargo.toml\", key = \"k\" }\n[s]\nwhat = \"S\"\nrun = [[\"true\", \"{.a.x}\"]]\n",
    )]);

    assert!(refusal.contains("where no brace is filled"), "{refusal}");
}

/// A step that produces a file marks nothing it runs with a switch: with none given, a file an earlier run left would stand for the one it makes.
#[test]
fn a_step_that_produces_a_file_runs_whatever_switch_is_given() {
    let refusal = refused(&[(
        "a",
        "what = \"A\"\nfast.switch = \"Fast\"\n[s]\nwhat = \"S\"\nproduces = { out = \"o\" }\nrun = [[\"true\"], [\"{.a.fast?}\", \"true\"]]\n",
    )]);

    assert!(
        refusal.contains("a file an earlier run left would pass for its own"),
        "{refusal}"
    );
}

/// A command is marked with a switch by its first string, in a list and in a table's `do` alike, and holds the items after it.
#[test]
fn a_command_is_marked_with_a_switch_by_its_first_string() {
    let tree = tree(&[(
        "a",
        "what = \"A\"\nfast.switch = \"Fast\"\n[s]\nwhat = \"S\"\nrun = [[\"true\"], [\"{.a.fast?}\", \"echo\", \"x\"], { in = \"d\", do = [\"{.a.fast?}\", \"echo\", \"x\"] }]\n",
    )])
    .unwrap();

    let run = &tree.steps[0].run;
    assert_eq!(run[0].switch(), None);
    for marked in &run[1..] {
        assert_eq!(marked.switch(), Some(&name("a.fast")));
        let Instruction::Command { items, .. } = marked else {
            panic!("the instruction is a command");
        };
        assert_eq!(
            items.iter().map(Item::written).collect::<Vec<_>>(),
            ["echo", "x"]
        );
    }
}

/// A step whose every command waits on a switch, and which requires nothing, would pass having run nothing, so it is refused; one that requires another has that to run.
#[test]
fn a_step_that_does_nothing_without_a_switch_is_refused() {
    let declared = "fast.switch = \"Fast\"\n";
    let run = "[[\"{.a.fast?}\", \"echo\"]]";

    assert!(
        run_refused(declared, run).contains("step `.a.s` does nothing where no switch is given"),
        "{}",
        run_refused(declared, run)
    );
    assert!(
        tree(&[(
            "a",
            &format!("what = \"A\"\n{declared}[t]\nwhat = \"T\"\nrun = [[\"true\"]]\n[s]\nwhat = \"S\"\nrequires = [\".a.t\"]\nrun = {run}\n"),
        )])
        .is_ok(),
        "a step that requires another was refused"
    );
}

/// A switch and a flag of one spelling cannot be told apart on a step's command line, as two flags cannot.
#[test]
fn a_step_reading_a_flag_and_a_switch_of_one_spelling_is_refused() {
    let refusal = refused(&[
        (
            "a",
            "what = \"A\"\nfast.switch = \"Fast\"\n[s]\nwhat = \"S\"\nrun = [[\"true\"], [\"{.a.fast?}\", \"echo\", [\"{.b.fast[]}\"]]]\n",
        ),
        (
            "b",
            "what = \"B\"\nfast = { flag = \"F\", else = [] }\n[t]\nwhat = \"T\"\nrun = [[\"echo\", [\"{.b.fast[]}\"]]]\n",
        ),
    ]);

    assert!(refusal.contains("are both `--fast`"), "{refusal}");
}
