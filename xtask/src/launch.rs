//! What a command's words launch.
//!
//! **A command is the words a person would type**, its environment stated beside them and never read off them, and its first word names the program: a tool's executable where the step names one, `{.tools.npm}`; the program the [`Setting`] states for that word where it states one, as whoever hands the setting over may name the very program that launched the run, so a step cannot resolve the word a second time and land somewhere else; and otherwise a program the `PATH` finds as written.

use {crate::Setting, std::process::Command};

#[cfg(test)]
mod tests;

/// What a command's words launch.
pub struct Launch {
    pub command: Command,
    pub arguments: Vec<String>,
}

/// What `words` launch in `setting`: the program the first names, with the rest its arguments.
pub fn launch(setting: &Setting, words: &[String]) -> Result<Launch, String> {
    let Some((program, arguments)) = words.split_first() else {
        return Err("a command whose words come to none names no program".to_string());
    };
    let command = match setting.programs.get(program) {
        Some(stated) => Command::new(stated),
        None => Command::new(program),
    };

    Ok(Launch {
        command,
        arguments: arguments.to_vec(),
    })
}
