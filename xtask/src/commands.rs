//! How a program is spawned and echoed: a step's command, and a program the runner asks for what it prints.
//!
//! **A verb names how a program is reached.** [`launch_in`] runs a command's words from a directory, and is how the runner performs a step's commands, echoing its command line before it runs, so the terminal reads as a transcript of the work; [`ask`] and [`ask_launched`] run a program for what it prints, and echo nothing.

use {
    crate::Launch,
    std::{
        path::Path,
        process::{Command, Stdio},
        sync::atomic::{AtomicBool, Ordering},
        time::{Duration, Instant},
    },
};

#[cfg(test)]
mod tests;

/// Where a command's output goes: to the terminal, because it is the user's to watch, or to the caller, because it is the program's to read.
enum Output {
    Streamed,
    Captured,
}

/// Whether a row has been said in this run, so every row after the first stands apart from the output above it.
static SAID: AtomicBool = AtomicBool::new(false);

/// The mark of a piece of work that passed, on the line that closes it.
const PASSED: &str = "✓";

/// The mark of a piece of work that did not pass.
const UNPASSED: &str = "✗";

/// How a piece of work ended and in how long, as the line closing it says it: `✓ 0.4s`.
pub fn ending(passed: bool, took: Duration) -> String {
    let mark = match passed {
        true => PASSED,
        false => UNPASSED,
    };

    format!("{mark} {:.1}s", took.as_secs_f64())
}

/// A command as its rows draw it: as its task file writes it, after the directory it runs in where that is not the root and the environment it sets where it sets one, `NAME=value`, each in a span of its own, so the command's span holds the command alone.
fn drawn(directory: Option<&str>, env: Option<&str>, command: &str) -> String {
    let within = directory.map(|directory| format!("in `{directory}`"));
    let with = env.map(|env| format!("with `{env}`"));
    let placed = within.into_iter().chain(with).collect::<Vec<_>>();
    match placed.is_empty() {
        true => format!("`{command}`"),
        false => format!("{}: `{command}`", placed.join(" ")),
    }
}

/// The row a command's output follows: opening guillemets alone, and the command ([`drawn`]).
pub fn opener(directory: Option<&str>, env: Option<&str>, command: &str) -> String {
    format!("««« {}", drawn(directory, env, command))
}

/// The row a command's output ends on: closing guillemets alone, the command again, so a step of several says which ended how, and its [`ending`].
pub fn closer(directory: Option<&str>, env: Option<&str>, command: &str, ending: &str) -> String {
    format!("»»» {}: {ending}", drawn(directory, env, command))
}

/// The row a step ends on, drawn apart from a command's: `===`, the step's name as the command line takes it, and its [`ending`], or that it was not run.
pub fn concluded(step: &str, ending: &str) -> String {
    format!("=== `{step}`: {ending}")
}

/// Say `row` apart from the output above it, a blank line above every row of the run but its first: an opener, or the row a step ends on.
pub fn say_apart(row: &str) {
    if SAID.swap(true, Ordering::Relaxed) {
        eprintln!();
    }
    eprintln!("{row}");
}

/// Say what is about to run, so a reader of the terminal finds where each piece of work begins: a step's command as its task file writes it.
pub fn say(directory: Option<&str>, env: Option<&str>, command: &str) {
    say_apart(&opener(directory, env, command));
}

/// The one spawn. A streamed command inherits both of the terminal's streams, its caller having said it ([`say`]); a captured one says nothing and pipes stdout back, leaving stderr inherited so a failure explains itself in the tool's own words rather than through this function. Either way a non-zero status is the error, as is a program the system cannot find, named with what the system said of it.
fn execute(
    directory: &Path,
    mut command: Command,
    arguments: &[&str],
    output: Output,
) -> Result<String, String> {
    command.args(arguments).current_dir(directory);

    let program = command.get_program().to_string_lossy().into_owned();
    let unspawned = |error: std::io::Error| format!("cannot run {program}: {error}");

    let (status, printed) = match output {
        Output::Streamed => {
            let status = command.status().map_err(unspawned)?;

            (status, String::new())
        }
        Output::Captured => {
            let produced = command
                .stdout(Stdio::piped())
                .spawn()
                .map_err(unspawned)?
                .wait_with_output()
                .map_err(|error| format!("cannot read from {program}: {error}"))?;

            (
                produced.status,
                String::from_utf8_lossy(&produced.stdout).into_owned(),
            )
        }
    };

    match status.success() {
        true => Ok(printed),
        false => Err(format!("{program} exited with {status}")),
    }
}

/// Run what `launched` names from `directory`, said first as `said`, a step's command as its task file writes it, and closed under the same words with how it ended and in how long ([`closer`]); fail with its status.
///
/// `within` is the directory as its task file writes it and `with` the environment the command sets, `NAME=value`, which both rows draw beside the command, each none where the command states none.
pub fn launch_in(
    directory: &Path,
    launched: Launch,
    within: Option<&str>,
    with: Option<&str>,
    said: &str,
) -> Result<(), String> {
    let Launch { command, arguments } = launched;
    let arguments = arguments.iter().map(String::as_str).collect::<Vec<_>>();

    say(within, with, said);
    let started = Instant::now();
    let ran = execute(directory, command, &arguments, Output::Streamed).map(drop);
    let ending = ending(ran.is_ok(), started.elapsed());
    eprintln!("{}", closer(within, with, said, &ending));

    ran
}

/// What `launched` prints, asked from `directory` as [`ask`] asks.
pub fn ask_launched(directory: &Path, launched: Launch) -> Result<String, String> {
    let Launch { command, arguments } = launched;
    let arguments = arguments.iter().map(String::as_str).collect::<Vec<_>>();

    execute(directory, command, &arguments, Output::Captured)
}

/// What a command printed, run from `directory`, for a caller that is asking rather than doing.
///
/// A question's answer is the program's to read, so nothing is echoed and nothing reaches the terminal unless the command writes to stderr — which a failing one does, in its own words. The step verbs above are the other half: their output is the user's, and streaming it live is the whole point of them.
pub fn ask(directory: &Path, command: Command, arguments: &[&str]) -> Result<String, String> {
    execute(directory, command, arguments, Output::Captured)
}
