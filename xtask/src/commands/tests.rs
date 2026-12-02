//! What a question gets back, and what either kind of spawn does with a command that fails or is not there.
//!
//! The subjects are `echo` and `false`, which every platform the runner builds for has, so what is under test is this module rather than a tool.

use {super::*, crate::test_support::*, crate::*};

#[test]
fn asking_a_command_returns_what_it_printed() {
    assert_eq!(
        ask(Path::new("/"), Command::new("echo"), &["hello"]),
        Ok("hello\n".into())
    );
}

#[test]
fn a_command_that_fails_is_an_error_naming_it_however_it_was_spawned() {
    let asked = ask(Path::new("/"), Command::new("false"), &[]).unwrap_err();
    assert!(asked.starts_with("false exited with"), "{asked}");

    let launched = launch_in(
        Path::new("/"),
        launch(&setting(), &["false".to_string()]).unwrap(),
        None,
        None,
        "false",
    )
    .unwrap_err();
    assert!(launched.starts_with("false exited with"), "{launched}");
}

#[test]
fn a_program_that_is_not_there_is_an_error_naming_it() {
    let missing = ask(Path::new("/"), Command::new("runner-no-such-program"), &[]).unwrap_err();

    assert!(
        missing.starts_with("cannot run runner-no-such-program:"),
        "{missing}"
    );
}

/// A command's rows open and close on its written form, each with one guillemet's direction, and a step's row is drawn apart from both: what a reader scrolling either way and the handoff's monitor find the edges of work by.
#[test]
fn a_commands_rows_face_its_output_and_a_steps_row_stands_apart() {
    let took = std::time::Duration::from_millis(440);

    assert_eq!(
        opener(None, None, "build fmt --all"),
        "««« `build fmt --all`"
    );
    assert_eq!(
        closer(None, None, "build fmt --all", &ending(true, took)),
        "»»» `build fmt --all`: ✓ 0.4s"
    );
    assert_eq!(
        concluded("app lint", &ending(false, took)),
        "=== `app lint`: ✗ 0.4s"
    );
}

/// A command run in a directory of its own is drawn after it, each in a span of its own, so the command's span holds what its task file writes and nothing else. Mutation-checked: with the directory and the command joined in one span, both rows differ.
#[test]
fn a_command_run_elsewhere_is_drawn_beside_its_directory() {
    let took = std::time::Duration::from_millis(100);

    assert_eq!(
        opener(Some("tools/editor"), None, "build fmt --all"),
        "««« in `tools/editor`: `build fmt --all`"
    );
    assert_eq!(
        closer(
            Some("tools/editor"),
            None,
            "build fmt --all",
            &ending(true, took)
        ),
        "»»» in `tools/editor`: `build fmt --all`: ✓ 0.1s"
    );
}

/// A command's environment is drawn in a span of its own, after its directory's where it states one, so the command's span still holds the command alone. Mutation-checked: with the environment left out of the row, both rows differ.
#[test]
fn a_command_s_environment_is_drawn_in_a_span_of_its_own() {
    let took = std::time::Duration::from_millis(100);

    assert_eq!(
        opener(None, Some("PAGE={.app.page} MODE=fast"), "node --test"),
        "««« with `PAGE={.app.page} MODE=fast`: `node --test`"
    );
    assert_eq!(
        closer(
            Some("tools/editor"),
            Some("MODE=fast"),
            "node --test",
            &ending(true, took)
        ),
        "»»» in `tools/editor` with `MODE=fast`: `node --test`: ✓ 0.1s"
    );
}
