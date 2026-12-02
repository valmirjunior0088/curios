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

#[test]
fn leading_assignments_set_the_environment() {
    assert_eq!(
        launched("PAGE=/bin/page node --test page.test.mjs"),
        (
            "node".to_string(),
            words("--test page.test.mjs"),
            vec![("PAGE".to_string(), "/bin/page".to_string())]
        )
    );
}

/// An assignment is one only before the program: a word holding `=` after it is an argument.
#[test]
fn an_equals_sign_after_the_program_is_an_argument() {
    assert_eq!(
        launched("runner check --no-tests=warn").1,
        words("check --no-tests=warn")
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
