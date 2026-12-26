//! What a run fills a command's braces with.
//!
//! **A variable is a constant of the run.** Each has one value for the whole run: what its file writes, what the command line gave, what a command printed, or what a key of another file holds, the last two asked once and only where a step that runs uses them. A value the runner fills, written after a `!`, is what the [`Setting`] states for it, computed before the run by whoever hands the setting over, but for [`STARTED`], which is when the step that reads it began; a tool stands for its executable's path, kept for the host the run is on, and data for its kept directory; and a produced file stands for its path, from the root wherever a step runs.
//!
//! **A value is a list of words, and none fails the step that reads it unless it states an `else`.** A command's output that printed nothing, or a flag the command line did not give, stands for the words of its `else`, `else = []` saying that none is fine; with no `else` the step fails, so a pattern that matches no file never turns the check of those files into a pass. Where a string writes `{.x}`, `x` is exactly one word, and the step fails otherwise.
//!
//! **What the command line gave is held to the steps that read it before the first runs.** A flag a scheduled step reads, whether the step was asked for or a step asked for runs after it, is given or states an `else`, and where a string stands for one word of it, it comes to one; a run that breaks either runs nothing ([`Values::hold_flags`]).

use {
    crate::{
        Fill, Instruction, Item, Name, Piece, Setting, Tree, Variable, Word, ask_launched,
        data_kept, executable, from_top, launch, not_one_word, spelled,
    },
    std::{
        cell::{Cell, RefCell},
        collections::{BTreeMap, BTreeSet},
        fs,
        path::PathBuf,
        time::{SystemTime, UNIX_EPOCH},
    },
    toml_edit::DocumentMut,
};

#[cfg(test)]
mod tests;

/// The one value the runner fills for each step rather than once a run, `{!started}`: when the step began, in nanoseconds from the epoch, which is before any command of it did. A step that has a program built and then runs it hands it on, for the program to say whether a file it was built from was written since.
pub const STARTED: &str = "started";

/// What the command line gave, by the name of the variable it fills.
pub type GivenValues = BTreeMap<Name, Vec<String>>;

/// The values one run fills braces with.
pub struct Values<'a> {
    setting: &'a Setting,
    tree: &'a Tree,
    given: &'a GivenValues,
    printed: RefCell<BTreeMap<Name, Vec<String>>>,
    read: RefCell<BTreeMap<Name, String>>,
    started: Cell<SystemTime>,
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
            started: Cell::new(SystemTime::now()),
        }
    }

    /// Another step begins, which is what [`STARTED`] stands for from here on.
    pub fn begin(&self) {
        self.started.set(SystemTime::now());
    }

    /// The words a command is: each string one word, and each list its strings in order once for each word of the value it marks, `{.x[]}` standing for that word.
    pub fn command(&self, items: &[Item]) -> Result<Vec<String>, String> {
        let mut command = Vec::new();
        for item in items {
            match item {
                Item::Word(word) => command.push(self.text(word)?),
                Item::Each { value, words } => {
                    for each in self.words(value)? {
                        for marked in words {
                            let around = marked
                                .around
                                .iter()
                                .map(|word| self.text(word))
                                .collect::<Result<Vec<_>, _>>()?;
                            command.push(around.join(&each));
                        }
                    }
                }
            }
        }

        Ok(command)
    }

    /// Where the produced file `name` is.
    pub fn path(&self, name: &Name) -> Result<PathBuf, String> {
        let path = self.text(&self.tree.produced[name].path)?;

        Ok(self.setting.root.join(path))
    }

    /// The words the value `fill` stands for: a variable's as written, printed or read, the values the command line gave, in order, and one word for a value the runner fills, a produced file, a tool and data; the words of its `else` where a command printed nothing or the command line gave nothing, and a refusal where that leaves none and it states no `else`.
    fn words(&self, fill: &Fill) -> Result<Vec<String>, String> {
        match fill {
            Fill::Variable(name) => match &self.tree.variables[name] {
                Variable::Words(words) => self.texts(words),
                Variable::Output { command, else_ } => {
                    let printed = self.printed(name, command)?;
                    match (printed.is_empty(), else_) {
                        (false, _) => Ok(printed),
                        (true, Some(else_)) => self.texts(else_),
                        (true, None) => Err(format!(
                            "`{}` is what `{}` prints, which printed nothing, and it states no `else`",
                            from_top(name),
                            command.join(" ")
                        )),
                    }
                }
                Variable::Read { path, key } => Ok(vec![self.read(name, path, key)?]),
            },
            Fill::Given(name) => match (
                self.given.get(name).filter(|given| !given.is_empty()),
                &self.tree.given[name].else_,
            ) {
                (Some(given), _) => Ok(given.clone()),
                (None, Some(else_)) => self.texts(else_),
                (None, None) => Err(format!(
                    "`{}` was not given, and it states no `else`",
                    from_top(name)
                )),
            },
            Fill::Filled(name) if name == STARTED => {
                let since = self
                    .started
                    .get()
                    .duration_since(UNIX_EPOCH)
                    .map_err(|error| format!("the clock stands before the epoch: {error}"))?;

                Ok(vec![since.as_nanos().to_string()])
            }
            Fill::Filled(name) => Ok(vec![self.setting.filled[name].clone()]),
            Fill::Produced(name) => Ok(vec![self.path(name)?.to_string_lossy().into_owned()]),
            Fill::Tool(name) => Ok(vec![
                executable(self.setting, self.tree, name)
                    .to_string_lossy()
                    .into_owned(),
            ]),
            Fill::Data(name) => Ok(vec![
                data_kept(self.setting, self.tree, name)
                    .to_string_lossy()
                    .into_owned(),
            ]),
        }
    }

    /// Hold what the command line gave to the steps `scheduled`, before the first runs: each flag one of them reads is given or states an `else`, and one a string stands for one word of, `{.x}`, comes to exactly one. Every refusal is said, each after the step it holds back.
    pub fn hold_flags(&self, scheduled: &[usize]) -> Result<(), String> {
        let mut refused = Vec::new();
        for &step in scheduled {
            let held = &self.tree.steps[step];
            let single = held
                .run
                .iter()
                .flat_map(Instruction::words)
                .flat_map(Word::single)
                .filter_map(|fill| match fill {
                    Fill::Given(name) => Some(name),
                    _ => None,
                })
                .collect::<BTreeSet<_>>();
            for name in self.tree.given_to(step) {
                let one = single.contains(&name);
                let fill = Fill::Given(name);
                let refusal = match self.words(&fill) {
                    Err(refusal) => refusal,
                    Ok(words) if one && words.len() != 1 => not_one_word(&fill, words.len()),
                    Ok(_) => continue,
                };
                refused.push(format!("`{}`: {refusal}", spelled(&held.name)));
            }
        }

        match refused.is_empty() {
            true => Ok(()),
            false => Err(refused.join("\n")),
        }
    }

    /// The strings `words` stand for, each one word.
    fn texts(&self, words: &[Word]) -> Result<Vec<String>, String> {
        words.iter().map(|word| self.text(word)).collect()
    }

    /// The one string `word` stands for: its text, each `{.x}` the one word `x` is, and each `{.x[, ]}` every word of `x` joined.
    pub fn text(&self, word: &Word) -> Result<String, String> {
        let mut text = String::new();
        for piece in &word.0 {
            match piece {
                Piece::Text(written) => text.push_str(written),
                Piece::Value(fill) => {
                    let words = self.words(fill)?;
                    let count = words.len();
                    let [one] =
                        <[String; 1]>::try_from(words).map_err(|_| not_one_word(fill, count))?;
                    text.push_str(&one);
                }
                Piece::Joined { value, between } => {
                    text.push_str(&self.words(value)?.join(between));
                }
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
            .and_then(toml_edit::Item::as_str)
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
