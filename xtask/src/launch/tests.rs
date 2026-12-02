//! What a command's words launch.

use {super::*, crate::test_support::*};

fn words(text: &str) -> Vec<String> {
    text.split(' ').map(str::to_string).collect()
}

fn launched(text: &str) -> (String, Vec<String>, Vec<(String, String)>) {
    let launch = launch(&setting(), &words(text)).unwrap();
    let environment = launch
        .command
        .get_envs()
        .map(|(name, value)| {
            (
                name.to_string_lossy().into_owned(),
                value.unwrap_or_default().to_string_lossy().into_owned(),
            )
        })
        .collect();

    (
        launch.command.get_program().to_string_lossy().into_owned(),
        launch.arguments,
        environment,
    )
}

/// No word is read by its look: a first word holding `=` is the program it names, and the environment is what a command states beside its words. Mutation-checked: with leading `NAME=value` words read as assignments, the first word sets the environment.
#[test]
fn no_word_is_read_as_an_assignment() {
    assert_eq!(
        launched("PAGE=/bin/page node --no-tests=warn"),
        (
            "PAGE=/bin/page".to_string(),
            words("node --no-tests=warn"),
            Vec::new()
        )
    );
}

/// A first word the setting states a program for launches that program, and any other is launched as written. Mutation-checked: with the setting's programs unread, `build` launches as written.
#[test]
fn a_first_word_the_setting_names_launches_the_program_it_states() {
    assert_eq!(
        launched("build --all").0,
        "true",
        "the setting's program for `build`"
    );
    assert_eq!(launched("make --all").0, "make");
}
