//! The command line, read off the tree: a subcommand for each group and step by its path, and the flags its steps read.
//!
//! **A path the tree does not hold cannot be written.** Each group is a subcommand whose own subcommands are what it holds, so a path naming a step the group does not hold is the parser's own error, and `--help` at any depth lists what is there, each step and each group described by its own `what`.
//!
//! **The path chooses the steps, and a flag never does.** A step's subcommand takes the flags its commands read, each `--` and the last key of its name, any number of times, and required where it states no `else`, and the switches they are marked with, spelled the same, once and with no value; a group's takes none. So a flag the step asked for does not read is the parser's own error, and none reaches the steps a run takes after it.

use {
    crate::{Given, GivenValues, Name, Setting, Tree, dotted},
    clap::{Arg, ArgAction, ArgMatches, Command, parser::ValueSource},
};

#[cfg(test)]
mod tests;

/// What the command line asked for: a step or a group, by its path, with the variables the command line gave.
#[derive(Debug, PartialEq, Eq)]
pub struct Asked {
    pub name: Name,
    pub given: GivenValues,
}

/// The command line the tree reads as, under the name and version `setting` states.
pub fn command(setting: &Setting, tree: &Tree) -> Command {
    let top = &tree.groups[&Vec::new()];
    let mut command = Command::new(setting.name.clone())
        .bin_name(setting.name.clone())
        .version(setting.version.clone())
        .about(top.description.clone())
        .subcommand_required(true)
        .arg_required_else_help(true)
        .help_template(
            "\
{name} {version}
{about-with-newline}
{usage-heading} {usage}

{all-args}{after-help}",
        );
    for child in &top.children {
        command = command.subcommand(task(tree, child));
    }

    command
}

/// The subcommand of the task `name`: what it holds, and the variables its steps take from the command line.
fn task(tree: &Tree, name: &Name) -> Command {
    let word = name.last().expect("a task has a name").clone();
    let about = match tree.groups.get(name) {
        Some(group) => group.description.clone(),
        None => tree.steps[tree.steps_of(name)[0]].description.clone(),
    };

    let mut command = Command::new(word).about(about);
    if let Some(group) = tree.groups.get(name) {
        for child in &group.children {
            command = command.subcommand(task(tree, child));
        }
    }
    // A step takes the flags its commands read, and a group none, so the path alone chooses the steps.
    if !tree.groups.contains_key(name) {
        for step in tree.steps_of(name) {
            for given in tree.given_to(step) {
                command = command.arg(flag(tree, &given));
            }
        }
    }

    command
}

/// The flag `name`: spelled `--` and its name's last key, given any number of times, and required where it states no `else`; or, where it is a switch, given once at most, with no value.
fn flag(tree: &Tree, name: &Name) -> Arg {
    let long = name.last().expect("a flag is named");
    let arg = Arg::new(dotted(name)).long(long.clone());
    if let Some(help) = tree.switches.get(name) {
        return arg.help(help.clone()).action(ArgAction::SetTrue);
    }
    let Given { help, else_ } = &tree.given[name];

    arg.value_name(long.to_uppercase())
        .help(help.clone())
        .required(else_.is_none())
        .action(ArgAction::Append)
}

/// What `matches`, of the command line `tree` reads as, asked for.
pub fn asked(tree: &Tree, matches: &ArgMatches) -> Asked {
    let mut name = Vec::new();
    let mut given = GivenValues::new();
    let mut current = matches;
    while let Some((word, below)) = current.subcommand() {
        name.push(word.to_string());
        for id in below.ids() {
            if below.value_source(id.as_str()) != Some(ValueSource::CommandLine) {
                continue;
            }
            let name = id.as_str().split('.').map(str::to_string).collect::<Name>();
            let values = match tree.switches.contains_key(&name) {
                true => Vec::new(),
                false => below
                    .get_many::<String>(id.as_str())
                    .into_iter()
                    .flatten()
                    .cloned()
                    .collect(),
            };
            given.insert(name, values);
        }
        current = below;
    }

    Asked { name, given }
}
