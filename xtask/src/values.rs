//! What a run fills a command's braces with.
//!
//! **A variable is a constant of the run.** Each has one value for the whole run: what its file writes, what the command line gave, what a command printed, or what a key of another file holds, the last two asked once and only where a step that runs uses them. A value the runner fills, written after a `!`, is what the [`Setting`] states for it, computed before the run by whoever hands the setting over; a tool stands for its executable's path, kept for the host the run is on, and data for its kept directory; and a produced file stands for its path, from the root wherever a step runs.

use {
    crate::{
        Fill, Given, Name, Piece, Setting, Tree, Variable, Word, ask_launched, data_kept,
        executable, from_top, launch,
    },
    std::{cell::RefCell, collections::BTreeMap, fs, path::PathBuf},
    toml_edit::{DocumentMut, Item},
};

#[cfg(test)]
mod tests;

/// What the command line gave, by the name of the variable it fills.
pub type GivenValues = BTreeMap<Name, Vec<String>>;

/// The argument `name` stands for: the last value the command line gave, or its `else` where it gave none; a required one the command line refuses missing before anything runs.
fn argued(given: Option<&Vec<String>>, else_: Option<&String>, name: &Name) -> String {
    given
        .and_then(|values| values.last())
        .or(else_)
        .unwrap_or_else(|| {
            panic!(
                "the command line refuses `{}` missing, for it states no `else`",
                from_top(name)
            )
        })
        .clone()
}

/// The values one run fills braces with.
pub struct Values<'a> {
    setting: &'a Setting,
    tree: &'a Tree,
    given: &'a GivenValues,
    printed: RefCell<BTreeMap<Name, Vec<String>>>,
    read: RefCell<BTreeMap<Name, String>>,
}

impl<'a> Values<'a> {
    /// The values of a run of `tree`, read in `setting`, with what the command line gave.
    pub fn new(setting: &'a Setting, tree: &'a Tree, given: &'a GivenValues) -> Self {
        Values {
            setting,
            tree,
            given,
            printed: RefCell::new(BTreeMap::new()),
            read: RefCell::new(BTreeMap::new()),
        }
    }

    /// The words a command is, or `None` where a command's output it reads came back empty, so the command has nothing to run on.
    pub fn command(&self, words: &[Word]) -> Result<Option<Vec<String>>, String> {
        let mut command = Vec::new();
        for word in words {
            match self.word(word)? {
                Some(words) => command.extend(words),
                None => return Ok(None),
            }
        }

        Ok(Some(command))
    }

    /// Where the produced file `name` is.
    pub fn path(&self, name: &Name) -> Result<PathBuf, String> {
        let path = self.text(&self.tree.produced[name].path)?;

        Ok(self.setting.root.join(path))
    }

    /// The words `word` stands for, or `None` where it reads a command's output that came back empty.
    fn word(&self, word: &Word) -> Result<Option<Vec<String>>, String> {
        let Some(fill) = word.alone() else {
            return self.text(word).map(|text| Some(vec![text]));
        };

        match fill {
            Fill::Variable(name) => match &self.tree.variables[name] {
                Variable::Words(words) => words
                    .iter()
                    .map(|word| self.text(word))
                    .collect::<Result<_, _>>()
                    .map(Some),
                Variable::Output(command) => {
                    let printed = self.printed(name, command)?;
                    Ok((!printed.is_empty()).then_some(printed))
                }
                Variable::Read { path, key } => Ok(Some(vec![self.read(name, path, key)?])),
            },
            Fill::Given(name) => match &self.tree.given[name] {
                // The command is handed the long spelling where the flag has one, so the echoed line reads by itself.
                Given::Flag { flags, .. } => {
                    let spelling = flags
                        .iter()
                        .find(|flag| flag.starts_with("--"))
                        .or(flags.first());
                    Ok(Some(
                        self.given
                            .get(name)
                            .into_iter()
                            .flatten()
                            .zip(spelling.into_iter().cycle())
                            .flat_map(|(value, spelling)| [spelling.clone(), value.clone()])
                            .collect(),
                    ))
                }
                Given::Argument { else_, .. } => Ok(Some(vec![argued(
                    self.given.get(name),
                    else_.as_ref(),
                    name,
                )])),
            },
            Fill::Filled(_) | Fill::Produced(_) | Fill::Tool(_) | Fill::Data(_) => {
                self.text(word).map(|text| Some(vec![text]))
            }
        }
    }

    /// The one string `word` stands for: its text, and each value it holds as the one word that value is.
    pub fn text(&self, word: &Word) -> Result<String, String> {
        let mut text = String::new();
        for piece in &word.0 {
            match piece {
                Piece::Text(written) => text.push_str(written),
                Piece::Value(Fill::Filled(name)) => text.push_str(&self.setting.filled[name]),
                Piece::Value(Fill::Produced(name)) => {
                    text.push_str(&self.path(name)?.to_string_lossy())
                }
                Piece::Value(Fill::Tool(name)) => {
                    text.push_str(&executable(self.setting, self.tree, name).to_string_lossy())
                }
                Piece::Value(Fill::Data(name)) => {
                    text.push_str(&data_kept(self.setting, self.tree, name).to_string_lossy())
                }
                Piece::Value(Fill::Variable(name)) => match &self.tree.variables[name] {
                    Variable::Words(words) => {
                        for word in words {
                            text.push_str(&self.text(word)?);
                        }
                    }
                    Variable::Read { path, key } => text.push_str(&self.read(name, path, key)?),
                    Variable::Output(_) => {
                        unreachable!("the reader keeps `{}` a word of its own", from_top(name))
                    }
                },
                Piece::Value(Fill::Given(name)) => match &self.tree.given[name] {
                    Given::Argument { else_, .. } => {
                        text.push_str(&argued(self.given.get(name), else_.as_ref(), name))
                    }
                    Given::Flag { .. } => {
                        unreachable!("the reader keeps `{}` a word of its own", from_top(name))
                    }
                },
            }
        }

        Ok(text)
    }

    /// The string the key `key` of the TOML file at `path` holds, from the root, read once a run.
    fn read(&self, name: &Name, path: &str, key: &[String]) -> Result<String, String> {
        if let Some(read) = self.read.borrow().get(name) {
            return Ok(read.clone());
        }

        let refused = |why: String| {
            format!(
                "`{}` is what `{path}` holds at `{}`: {why}",
                from_top(name),
                key.join(".")
            )
        };
        let text = fs::read_to_string(self.setting.root.join(path))
            .map_err(|error| refused(error.to_string()))?;
        let document = text
            .parse::<DocumentMut>()
            .map_err(|error| refused(error.to_string()))?;
        let read = key
            .iter()
            .try_fold(document.as_item(), |item, key| item.get(key))
            .and_then(Item::as_str)
            .ok_or_else(|| refused("no string stands there".to_string()))?
            .to_string();
        self.read.borrow_mut().insert(name.clone(), read.clone());

        Ok(read)
    }

    /// What `command` prints, a word to a line, asked once a run, launched as a step's command is.
    fn printed(&self, name: &Name, command: &[String]) -> Result<Vec<String>, String> {
        if let Some(printed) = self.printed.borrow().get(name) {
            return Ok(printed.clone());
        }

        let output = launch(self.setting, command)
            .and_then(|launched| ask_launched(&self.setting.root, launched))
            .map_err(|error| {
                format!(
                    "`{}` is what `{}` prints: {error}",
                    from_top(name),
                    command.join(" ")
                )
            })?;
        let printed = output
            .lines()
            .filter(|line| !line.is_empty())
            .map(str::to_string)
            .collect::<Vec<_>>();
        self.printed
            .borrow_mut()
            .insert(name.clone(), printed.clone());

        Ok(printed)
    }
}
