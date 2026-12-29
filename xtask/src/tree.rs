//! The task files read into one tree, and every refusal reading them can make.
//!
//! **A file is a group, and a key's meaning is where it sits.** The top's file is the group every other file belongs to, each a group under the name it is handed with. A file's top level holds `what`, its values and its steps and groups, and the top's holds `config`, `tools` and `data` beside them: a table that states its `what` is a task, and every other key a value — words, a command's output (`run` and its `else`), a key of another file (`read` and `key`), or a flag the command line gives (`flag`, its help, and its `else`) — or a table of values, each named by its path, `.app.scripts.check`. A group holds its `what` and its steps and groups; a step holds `what`, `requires`, `consumes`, `produces` and `run`, and no table of its own. So whether a key is an attribute, a value or a child is read off where it sits, and one out of place is refused rather than guessed at.
//!
//! **A name is the path to where it is declared, written from the top with a leading `.`, and it names one thing.** Each segment is a key, read from the top one projection at a time: a step or a group is its tables, `.app.lint.style`; a value sits at its file's top, `.app.edition`; a tool under the top's `tools`, `.tools.engine`, and its version beneath it, `.tools.engine.version`; data under the top's `data`, `.data.cases`; and a produced file under its step's `produces`, `.app.build.produces.binary`. So a name reads the same wherever it is written, and says where to find what it names. `requires` names steps and groups, `consumes` produced files, and the braces in a command a variable, a tool, data or a produced file, or, with a `!` where the `.` stands, a value the runner fills, one the [`Setting`] states. Each resolves as the tree is read, so a name that names nothing, one written without its `.`, or one naming the wrong kind of thing, is refused before anything runs, and so is a command that reads a file its step does not consume, which would run without the edge that orders it.
//!
//! **A command's environment is stated beside it, and no word is read by its look.** A command written as a table states what it sets in `env`, `{ env = { NAME = "value" }, do = items }`, each value one string, so a first word holding `=` is the program it names.
//!
//! **A value is a list of words, and a command says where each word goes.** A command's items are strings and lists ([`Item`]). A string is one word: in it `{.x}` is the one word `x` is, and `{.x[, ]}` every word of `x` with what the brackets hold between each two. A list is written once for each word of the one value it marks, `{.x[]}`, which it may name more than once beside other values, so `["--package", "{.app.package[]}"]` is the option before each package and nothing where there is none. A form means the same alone and beside other text, and braces change nothing outside them. Where the files say how many words a value is, a `{.x}` of any other number is refused as they are read, and otherwise as the run fills it ([`values`](mod@crate::values)); a mark outside a list, a list that marks no value or two, and a list inside a list are refused here.

use {
    crate::{Patience, Refusal, Setting},
    std::{
        collections::{BTreeMap, BTreeSet},
        fs,
        ops::Range,
        time::Duration,
    },
    toml_edit::{Array, Document, TableLike},
};

#[cfg(test)]
pub mod test_support;

#[cfg(test)]
mod data_tests;
#[cfg(test)]
mod instruction_tests;
#[cfg(test)]
mod layout_tests;
#[cfg(test)]
mod name_tests;
#[cfg(test)]
mod tool_tests;
#[cfg(test)]
mod word_tests;

/// The keys a step may hold.
const STEP_KEYS: [&str; 5] = ["what", "requires", "consumes", "produces", "run"];

/// What names a task, a variable or a produced file: its words from the top, as the command line spells a task.
pub type Name = Vec<String>;

/// A name's words joined by dots.
pub fn dotted(name: &[String]) -> String {
    name.join(".")
}

/// A name as a file writes it: the path from the top, with its leading `.`.
pub fn from_top(name: &[String]) -> String {
    format!(".{}", dotted(name))
}

/// A name as the command line spells it, with spaces.
pub fn spelled(name: &[String]) -> String {
    name.join(" ")
}

/// The task files, read and resolved.
#[derive(Debug)]
pub struct Tree {
    /// Every step, in the order the tree writes them: the top's own, then each group's file's in the order they were handed over, each in its own order.
    pub steps: Vec<Step>,
    /// Every group by its name, the top's included under the empty name: the steps it holds, at any depth, in order.
    pub groups: BTreeMap<Name, Group>,
    pub variables: BTreeMap<Name, Variable>,
    /// What the command line may give a run, by name.
    pub given: BTreeMap<Name, Given>,
    /// What the command line may say of a run and gives no value for, each by its help.
    pub switches: BTreeMap<Name, String>,
    pub produced: BTreeMap<Name, Produced>,
    pub tools: BTreeMap<Name, Tool>,
    pub data: BTreeMap<Name, Data>,
}

#[derive(Debug)]
pub struct Group {
    /// What the group is for, as it states it: a file's at its top, a group's inside a file under its own `what`.
    pub description: String,
    /// The groups and steps directly inside it, in order.
    pub children: Vec<Name>,
    /// The steps it holds, at any depth, in order, by their place in [`Tree::steps`].
    pub steps: Vec<usize>,
}

#[derive(Debug)]
pub struct Step {
    pub name: Name,
    pub description: String,
    /// The steps and groups that always run first, resolved.
    pub requires: Vec<Name>,
    /// The files other steps produce that this one reads, resolved.
    pub consumes: Vec<Name>,
    /// The files this step makes, by their names.
    pub produces: Vec<Name>,
    /// What it runs, in order.
    pub run: Vec<Instruction>,
}

/// One thing a step runs.
#[derive(Debug)]
pub enum Instruction {
    /// A command: what a person would type, the program first, each item a word or a list ([`Item`]); the directory it runs in, from the repository's root, where it states one, `{ in = directory, do = items }`; the environment it sets, each name's value one string, in the order written, `{ env = { NAME = "value" }, do = items }`; and the switch it is marked with, `{.x?}`, where it runs only when that is given.
    Command {
        switch: Option<Name>,
        items: Vec<Item>,
        directory: Option<Word>,
        env: Vec<(String, Word)>,
    },
    /// A file written whole: where, under its directory where it states one, `{ in = directory, write = path, contents = text }`, and from the repository's root otherwise, and what it holds.
    Write {
        path: Word,
        contents: Word,
        directory: Option<Word>,
    },
}

impl Instruction {
    /// Every string the instruction holds, each around a list's marks among them.
    pub fn words(&self) -> Vec<&Word> {
        match self {
            Instruction::Command {
                items,
                directory,
                env,
                ..
            } => items
                .iter()
                .flat_map(Item::words)
                .chain(directory)
                .chain(env.iter().map(|(_, value)| value))
                .collect(),
            Instruction::Write {
                path,
                contents,
                directory,
            } => [path, contents].into_iter().chain(directory).collect(),
        }
    }

    /// Every value the instruction's braces stand for.
    pub fn fills(&self) -> impl Iterator<Item = &Fill> {
        match self {
            Instruction::Command {
                items,
                directory,
                env,
                ..
            } => items
                .iter()
                .flat_map(Item::fills)
                .chain(
                    directory
                        .iter()
                        .chain(env.iter().map(|(_, value)| value))
                        .flat_map(Word::fills),
                )
                .collect::<Vec<_>>(),
            Instruction::Write {
                path,
                contents,
                directory,
            } => [path, contents]
                .into_iter()
                .chain(directory)
                .flat_map(Word::fills)
                .collect(),
        }
        .into_iter()
    }

    /// The switch the instruction is marked with, where it runs only when that is given.
    pub fn switch(&self) -> Option<&Name> {
        match self {
            Instruction::Command { switch, .. } => switch.as_ref(),
            Instruction::Write { .. } => None,
        }
    }

    /// Every flag and switch the instruction reads: those its braces name, and the one it is marked with.
    fn given(&self) -> impl Iterator<Item = &Name> {
        self.fills()
            .filter_map(|fill| match fill {
                Fill::Given(name) | Fill::Switch(name) => Some(name),
                _ => None,
            })
            .chain(self.switch())
    }
}

/// One item of a command: a string, which is one word, or a list, written once for each word of the one value it marks.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Item {
    /// A string: `--all`, `{.tools.engine}`, `--target={!platform}`.
    Word(Word),
    /// A list, `["--package", "{.app.package[]}"]`: its strings in order, once for each word of `value`, the value it marks `{.x[]}`, and nothing where that is no word. A list marked with a switch, `["{.app.fast?}", "--release"]`, is written once where that is given and not otherwise, its mark no string of it.
    Each { value: Fill, words: Vec<Marked> },
}

/// A string of a list: the words around each place it marks, the word of the list's value standing between each two, so `--package={.x[]}` is `--package=` and an empty word, and a string that marks nothing is one word.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Marked {
    pub around: Vec<Word>,
}

impl Item {
    /// The strings the item holds: itself, or each word around a list's marks.
    fn words(&self) -> Vec<&Word> {
        match self {
            Item::Word(word) => vec![word],
            Item::Each { words, .. } => words.iter().flat_map(|marked| &marked.around).collect(),
        }
    }

    /// Every value the item's braces stand for.
    pub fn fills(&self) -> impl Iterator<Item = &Fill> {
        match self {
            Item::Word(word) => word.fills().collect::<Vec<_>>(),
            Item::Each { value, words } => [value]
                .into_iter()
                .chain(
                    words
                        .iter()
                        .flat_map(|marked| &marked.around)
                        .flat_map(Word::fills),
                )
                .collect(),
        }
        .into_iter()
    }

    /// The item as a task file writes it, a list in brackets and its value marked where it stands, `[--package {.app.package[]}]`.
    pub fn written(&self) -> String {
        match self {
            Item::Word(word) => word.written(),
            Item::Each { value, words } => {
                let mark = marking(value);
                let first = matches!(value, Fill::Switch(_)).then(|| mark.clone());
                let strings = first
                    .into_iter()
                    .chain(words.iter().map(|marked| {
                        marked
                            .around
                            .iter()
                            .map(Word::written)
                            .collect::<Vec<_>>()
                            .join(&mark)
                    }))
                    .collect::<Vec<_>>();

                format!("[{}]", strings.join(" "))
            }
        }
    }
}

/// The keys a write holds, besides which it holds none.
const WRITE_KEYS: [&str; 4] = ["in", "write", "contents", "template"];

/// The keys a command written as a table holds, besides which it holds none.
const COMMAND_KEYS: [&str; 3] = ["in", "do", "env"];

/// A file a step makes: where it is, and which step makes it.
#[derive(Debug)]
pub struct Produced {
    pub path: Word,
    pub producer: usize,
}

/// An executable a step names, `{.tools.node}`, kept in the runner's own directory of kept things before a run's first step.
#[derive(Debug)]
pub enum Tool {
    /// One fetched itself, from a download of its own on each host.
    Fetched(Fetched),
    /// One another tool's download holds, at `path` inside it: npm in Node's.
    Shipped { archive: Name, path: String },
}

/// A tool fetched from a download of its own.
#[derive(Debug)]
pub struct Fetched {
    pub version: String,
    /// Each host's download, by its triple.
    pub downloads: BTreeMap<String, Published>,
    /// How long its download waits.
    pub patience: Patience,
}

/// Where a host fetches a tool from, the digest its download has, and how it is kept.
#[derive(Debug)]
pub struct Published {
    pub url: Word,
    pub sha256: String,
    pub shape: Shape,
    /// Where the executable sits in a download kept as a directory: the tool's own name where the files write none.
    pub path: String,
}

/// A directory of data a step or a build reads, `{.data.json}`, kept beside what reads it, checked by the digest of its files, the same on every host: fetched before a run's first step where a step of the run names it, and before any run's where a build reads it.
#[derive(Debug)]
pub struct Data {
    /// The version the data is pinned at: a commit, where a forge generates its archive.
    pub version: String,
    /// Where it is published: a gzipped tarball, or the directory its files stand under.
    pub url: Word,
    /// How it is published and what of it is kept.
    pub form: Form,
    /// The digest of the files the kept directory holds, as `tree_sha256_hex` writes it.
    pub sha256: String,
    /// The directory whose build reads it, from the root: the data is kept beside it, in its directory of kept things, `<directory>/<kept>/<name>-<version>`, where its build finds it as it finds everything it keeps. `None` where a step's command reads it, and it is kept with the runner's own, under `data`.
    pub beside: Option<String>,
    /// How long its download waits.
    pub patience: Patience,
}

/// How data is published and what of it is kept, as its table states it: an archive, whole or the `path` of one directory of it, or `files`.
#[derive(Debug, PartialEq, Eq)]
pub enum Form {
    /// One directory of a gzipped tarball, from the archive's top, its sole top directory taken as the contents: the whole of it where the path is empty, which is what an archive stating no `path` keeps.
    Directory(String),
    /// Files published one by one, each at its path under the URL, kept at that path.
    Files(Vec<String>),
}

/// The keys data holds, of which an archive may state the `path` it keeps and data that is no archive states its `files`, and `beside` where a build reads it.
const DATA_KEYS: [&str; 6] = ["version", "url", "path", "files", "sha256", "beside"];

/// How a download is kept, read off the end of its URL: a gzipped tarball, `.tar.gz`, is unpacked into a directory; a gzipped file, `.gz`, is decoded into the executable; anything else is the executable as it was downloaded.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Shape {
    Tarball,
    Gzipped,
    Bare,
}

/// Where the runner's own settings are stated: once, at the top of the top's file, `top`.
fn config_at_the_top(top: &str) -> String {
    format!("`config` belongs at the top of `{top}`, where the runner's settings are stated")
}

/// Where a tool is declared: once, at the top of the top's file, `top`, where every tool the steps run stands together.
fn tools_at_the_top(top: &str) -> String {
    format!("`tools` belongs at the top of `{top}`, where every tool is declared")
}

/// Where data is declared: at the top of the top's file, `top`, beside the tools, whose fetch it shares.
fn data_at_the_top(top: &str) -> String {
    format!("`data` belongs at the top of `{top}`, where all data is declared")
}

/// The keys a tool fetched itself holds, and those of one shipped in another's download.
const FETCHED_KEYS: [&str; 4] = ["version", "url", "sha256", "path"];
const SHIPPED_KEYS: [&str; 2] = ["archive", "path"];

/// A named value of a file, the same for the whole run: a list of words, wherever it is from.
#[derive(Debug, PartialEq, Eq)]
pub enum Variable {
    /// Words as written, at least one, each of which may hold a value the runner fills (`runner_word`): a string is one, a list each of its items.
    Words(Vec<Word>),
    /// What a command prints, a word to a line, asked once a run and only where a step that uses it runs, and the words of its `else` where it prints none: a step that reads it fails where it prints none and states no `else`. The command's words hold what a variable's do.
    Output {
        command: Vec<Word>,
        else_: Option<Vec<Word>>,
    },
    /// The string a key of a TOML file holds, `key` its keys from the file's top, read once a run and only where a step that uses it runs: a value another file owns, stated there alone.
    Read { path: String, key: Vec<String> },
}

impl Variable {
    /// How many words the variable stands for, where the files say: not for a command's output.
    fn counted(&self) -> Option<usize> {
        match self {
            Variable::Words(words) => Some(words.len()),
            Variable::Read { .. } => Some(1),
            Variable::Output { .. } => None,
        }
    }
}

/// A flag the command line may give a run, `{ flag = help, else = words }`: the one thing it gives, spelled `--` and the last key of its name, `--package`, and given any number of times. It stands for the values given, in order, and for the words of its `else` where none is; where it states no `else` it is required. A step takes the flags its commands read, and a group none, so the path alone chooses the steps and a flag never does; a flag named `help`, which is the command line's own, and a step reading two flags of one spelling are refused as the files are read.
#[derive(Debug, PartialEq, Eq)]
pub struct Given {
    pub help: String,
    pub else_: Option<Vec<Word>>,
}

/// One word of a command: text, and the values its braces stand for.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Word(pub Vec<Piece>);

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Piece {
    Text(String),
    /// `{.x}`: the one word the value is, and a refusal where it is any other number of words.
    Value(Fill),
    /// `{.x[, ]}`: every word of the value, `between` standing between each two.
    Joined {
        value: Fill,
        between: String,
    },
}

/// What a pair of braces stands for.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Fill {
    /// A value the runner fills, `!name`, by its name: one the [`Setting`] states.
    Filled(String),
    Variable(Name),
    /// A value the command line gives a run.
    Given(Name),
    /// Whether the command line gives a run the switch, which marks a list and is no word of one.
    Switch(Name),
    /// A produced file's path.
    Produced(Name),
    /// A tool's executable, kept for the host the run is on.
    Tool(Name),
    /// The directory data is kept as.
    Data(Name),
}

impl Fill {
    /// What a task file writes between the braces: a value the runner fills by its `!` name, and any other value by its path from the top.
    pub fn written(&self) -> String {
        match self {
            Fill::Filled(name) => format!("!{name}"),
            Fill::Variable(name)
            | Fill::Given(name)
            | Fill::Switch(name)
            | Fill::Produced(name)
            | Fill::Tool(name)
            | Fill::Data(name) => from_top(name),
        }
    }
}

/// The mark a list holds for `value`: `{.x?}` for a switch, and `{.x[]}` for a value it is written once for each word of.
fn marking(value: &Fill) -> String {
    match value {
        Fill::Switch(name) => format!("{{{}?}}", from_top(name)),
        value => format!("{{{}[]}}", value.written()),
    }
}

impl Word {
    /// The word that is `text` and holds no value.
    pub fn text(text: String) -> Self {
        Self(vec![Piece::Text(text)])
    }

    /// The word as a task file writes it, each value by its braces, what a reader looks the value up by, and each control character escaped as TOML writes it, so a row is one line.
    pub fn written(&self) -> String {
        self.0
            .iter()
            .map(|piece| match piece {
                Piece::Text(text) => escaped(text),
                Piece::Value(fill) => format!("{{{}}}", fill.written()),
                Piece::Joined { value, between } => {
                    format!("{{{}[{}]}}", value.written(), escaped(between))
                }
            })
            .collect()
    }

    /// The values the word's braces stand for.
    pub fn fills(&self) -> impl Iterator<Item = &Fill> {
        self.0.iter().filter_map(|piece| match piece {
            Piece::Value(fill) | Piece::Joined { value: fill, .. } => Some(fill),
            Piece::Text(_) => None,
        })
    }

    /// The values the word stands for one word of each, `{.x}`, and not those it joins, `{.x[, ]}`.
    pub fn single(&self) -> impl Iterator<Item = &Fill> {
        self.0.iter().filter_map(|piece| match piece {
            Piece::Value(fill) => Some(fill),
            Piece::Joined { .. } | Piece::Text(_) => None,
        })
    }
}

/// `text` with each control character escaped as a TOML string writes it: `\t`, `\n`, `\u001F`.
fn escaped(text: &str) -> String {
    text.chars()
        .map(|character| match character {
            '\u{8}' => "\\b".to_string(),
            '\t' => "\\t".to_string(),
            '\n' => "\\n".to_string(),
            '\u{c}' => "\\f".to_string(),
            '\r' => "\\r".to_string(),
            _ if character.is_control() => format!("\\u{:04X}", u32::from(character)),
            _ => character.to_string(),
        })
        .collect()
}

/// The refusal of `{.x}` where `fill` is `count` words, since it stands for exactly one.
pub fn not_one_word(fill: &Fill, count: usize) -> String {
    let written = fill.written();
    format!(
        "`{{{written}}}` stands for one word, and `{written}` is {count}: a list, `[\"{{{written}[]}}\"]`, is written once for each of its words, and `{{{written}[ ]}}` joins them in one"
    )
}

/// One file as read: its text, as a refusal quotes it, the name its group takes, the setting it is read in, and the top's file's path, as a refusal of what belongs there names it.
struct File<'a> {
    path: &'a str,
    text: &'a str,
    scope: Name,
    setting: &'a Setting,
    top: &'a str,
}

impl File<'_> {
    /// A refusal about `span` of this file, or the whole file where it has none.
    fn refuse(&self, span: Option<Range<usize>>, message: String) -> Refusal {
        match span {
            Some(span) => Refusal::at(self.path, self.text, span, message),
            None => Refusal::about(self.path, message),
        }
    }
}

/// A step as written, before its names resolve.
struct Written<'a> {
    file: usize,
    name: Name,
    table: &'a dyn TableLike,
    span: Option<Range<usize>>,
}

/// What a name declares.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Kind {
    Task,
    Variable,
    Given,
    Switch,
    Produced,
    Tool,
    Data,
}

impl Tree {
    /// The tree the task files make, read in `setting`: the top's, `(path, text)`, and each group's under it, `(name, path, text)`, where `path` is what a refusal names the file by.
    pub fn parse(
        setting: &Setting,
        top: (&str, &str),
        groups: &[(&str, &str, &str)],
    ) -> Result<Self, Refusal> {
        let (top_path, top_text) = top;
        let files = [(None, top_path, top_text)]
            .into_iter()
            .chain(
                groups
                    .iter()
                    .map(|&(name, path, text)| (Some(name), path, text)),
            )
            .map(|(name, path, text)| File {
                path,
                text,
                scope: name.into_iter().map(str::to_string).collect(),
                setting,
                top: top_path,
            })
            .collect::<Vec<_>>();
        let documents = files
            .iter()
            .map(|file| {
                Document::parse(file.text).map_err(|error| {
                    file.refuse(error.span(), error.message().trim_end().to_string())
                })
            })
            .collect::<Result<Vec<_>, _>>()?;

        let mut tree = Tree {
            steps: Vec::new(),
            groups: BTreeMap::new(),
            variables: BTreeMap::new(),
            given: BTreeMap::new(),
            switches: BTreeMap::new(),
            produced: BTreeMap::new(),
            tools: BTreeMap::new(),
            data: BTreeMap::new(),
        };
        let mut kinds = BTreeMap::<Name, Kind>::new();
        let mut written = Vec::new();
        let mut tools = Vec::new();
        let mut data = Vec::new();
        let mut patience = None;

        // The first pass declares every name, so the second resolves against the whole tree whatever order its files come in.
        for (index, (file, document)) in files.iter().zip(&documents).enumerate() {
            let top = document.as_table();
            let mut description = None;
            let mut children = Vec::new();
            for (key, item) in top.iter() {
                let span = top.key(key).and_then(|key| key.span());
                match key {
                    "what" => description = Some(text_of(file, item, "what")?),
                    "config" => {
                        if !file.scope.is_empty() {
                            return Err(file.refuse(span, config_at_the_top(file.top)));
                        }
                        patience = Some(patience_of(file, item)?);
                    }
                    "tools" => {
                        if !file.scope.is_empty() {
                            return Err(file.refuse(span, tools_at_the_top(file.top)));
                        }
                        let table = item.as_table_like().ok_or_else(|| {
                            file.refuse(
                                item.span(),
                                "`tools` is a table of tools by name".to_string(),
                            )
                        })?;
                        for (key, value) in table.iter() {
                            let name = scoped(&scoped(&file.scope, "tools"), key);
                            let span = table.key(key).and_then(|key| key.span());
                            declare(&mut kinds, file, &name, Kind::Tool, span)?;
                            let entry = value.as_table_like().ok_or_else(|| {
                                file.refuse(
                                    value.span(),
                                    format!("tool `{key}` is a table: its `version`, `url` and `sha256`, or the `archive` it ships in"),
                                )
                            })?;
                            // A tool's version is a value its downloads' URLs write, `{.tools.node.version}`.
                            if let Some(version) = entry.get("version") {
                                let version_name = scoped(&name, "version");
                                declare(
                                    &mut kinds,
                                    file,
                                    &version_name,
                                    Kind::Variable,
                                    version.span(),
                                )?;
                                let version = text_of(file, version, "version")?;
                                tree.variables.insert(
                                    version_name,
                                    Variable::Words(vec![Word::text(version)]),
                                );
                            }
                            tools.push(Written {
                                file: index,
                                name,
                                table: entry,
                                span: value.span(),
                            });
                        }
                    }
                    "data" => {
                        if !file.scope.is_empty() {
                            return Err(file.refuse(span, data_at_the_top(file.top)));
                        }
                        let table = item.as_table_like().ok_or_else(|| {
                            file.refuse(
                                item.span(),
                                "`data` is a table of data by name".to_string(),
                            )
                        })?;
                        for (key, value) in table.iter() {
                            let name = scoped(&scoped(&file.scope, "data"), key);
                            let span = table.key(key).and_then(|key| key.span());
                            declare(&mut kinds, file, &name, Kind::Data, span)?;
                            let entry = value.as_table_like().ok_or_else(|| {
                                file.refuse(
                                    value.span(),
                                    format!("data `{key}` is a table: its `version`, `url`, `sha256`, and its `path` or `files`"),
                                )
                            })?;
                            // Its version is a value its URL writes, `{.data.json.version}`.
                            if let Some(version) = entry.get("version") {
                                let version_name = scoped(&name, "version");
                                declare(
                                    &mut kinds,
                                    file,
                                    &version_name,
                                    Kind::Variable,
                                    version.span(),
                                )?;
                                let version = text_of(file, version, "version")?;
                                tree.variables.insert(
                                    version_name,
                                    Variable::Words(vec![Word::text(version)]),
                                );
                            }
                            data.push(Written {
                                file: index,
                                name,
                                table: entry,
                                span: value.span(),
                            });
                        }
                    }
                    // Every other key is a value of the file's or a task: a table that states its `what` is a task, and so is any table no value's keys make.
                    _ if valued(item) || of_values(item) => {
                        values_of(
                            file,
                            scoped(&file.scope, key),
                            item,
                            span,
                            &mut kinds,
                            &mut tree,
                        )?;
                    }
                    _ => {
                        let name = scoped(&file.scope, key);
                        declare(&mut kinds, file, &name, Kind::Task, span.clone())?;
                        let table = item.as_table_like().ok_or_else(|| {
                            file.refuse(
                                span.clone(),
                                format!("`{key}` is out of place: a file's top holds its `what`, its values, and its steps and groups as tables"),
                            )
                        })?;
                        children.push(name.clone());
                        walk(
                            file,
                            index,
                            name,
                            table,
                            item.span(),
                            &mut tree,
                            &mut written,
                        )?;
                    }
                }
            }

            let description = description.ok_or_else(|| {
                file.refuse(None, "has no `what`, which a file's top states".to_string())
            })?;
            tree.groups.insert(
                file.scope.clone(),
                Group {
                    description,
                    children,
                    steps: Vec::new(),
                },
            );
            if !file.scope.is_empty() {
                tree.groups
                    .get_mut(&Vec::new())
                    .expect("the root file comes first")
                    .children
                    .push(file.scope.clone());
                declare(&mut kinds, &files[0], &file.scope, Kind::Task, None)?;
            }
        }

        for step in &written {
            let file = &files[step.file];
            if let Some(produces) = step.table.get("produces") {
                let table = produces.as_table_like().ok_or_else(|| {
                    file.refuse(
                        produces.span(),
                        "`produces` is a table of names and paths".to_string(),
                    )
                })?;
                for (name, value) in table.iter() {
                    let name = scoped(&scoped(&step.name, "produces"), name);
                    declare(&mut kinds, file, &name, Kind::Produced, value.span())?;
                }
            }
        }

        let waiting = |written: &Written<'_>| {
            patience.as_ref().ok_or_else(|| {
                files[written.file].refuse(
                    written.span.clone(),
                    format!(
                        "`{}` is downloaded, and no `config.download_timeout` says how many seconds a download may stay silent",
                        from_top(&written.name)
                    ),
                )
            })
        };
        for tool in &tools {
            let read = tool_of(
                &files[tool.file],
                tool,
                waiting(tool)?,
                &kinds,
                &tree.variables,
            )?;
            tree.tools.insert(tool.name.clone(), read);
        }
        tree.refuse_tools(&files, &tools)?;
        for written in &data {
            let read = data_of(
                &files[written.file],
                written,
                waiting(written)?,
                &kinds,
                &tree.variables,
            )?;
            tree.data.insert(written.name.clone(), read);
        }

        // The second pass resolves each step's names against every declaration.
        let mut steps = Vec::new();
        for (index, step) in written.iter().enumerate() {
            let file = &files[step.file];
            let resolve = |text: &str, span: Option<Range<usize>>| {
                let name =
                    resolved(text).ok_or_else(|| file.refuse(span.clone(), unrooted(text)))?;
                match kinds.get(&name) {
                    Some(kind) => Ok((name, *kind)),
                    None => Err(file.refuse(span, format!("`{text}` names nothing"))),
                }
            };

            let description = match step.table.get("what") {
                Some(item) => text_of(file, item, "what")?,
                None => {
                    return Err(file.refuse(
                        step.span.clone(),
                        format!("step `{}` has no `what`", from_top(&step.name)),
                    ));
                }
            };

            let mut requires = Vec::new();
            for (text, span) in strings_of(file, step.table.get("requires"), "requires")? {
                match resolve(&text, span.clone())? {
                    (name, Kind::Task) => requires.push(name),
                    _ => {
                        return Err(file.refuse(
                            span,
                            format!("`{text}` is no step or group: a file a step reads belongs in `consumes`"),
                        ));
                    }
                }
            }

            let mut consumes = Vec::new();
            for (text, span) in strings_of(file, step.table.get("consumes"), "consumes")? {
                match resolve(&text, span.clone())? {
                    (name, Kind::Produced) => consumes.push(name),
                    _ => {
                        return Err(file.refuse(
                            span,
                            format!("`{text}` is no produced file: a step another must run after belongs in `requires`"),
                        ));
                    }
                }
            }

            let mut produces = Vec::new();
            if let Some(table) = step
                .table
                .get("produces")
                .and_then(toml_edit::Item::as_table_like)
            {
                for (name, value) in table.iter() {
                    let path = value.as_str().ok_or_else(|| {
                        file.refuse(
                            value.span(),
                            format!("`{name}` is produced at a path, a string"),
                        )
                    })?;
                    let path = word_of(file, path, value.span(), &kinds, &tree.variables)?;
                    let name = scoped(&scoped(&step.name, "produces"), name);
                    tree.produced.insert(
                        name.clone(),
                        Produced {
                            path,
                            producer: index,
                        },
                    );
                    produces.push(name);
                }
            }

            // What the step runs is held to reading only the produced files the step is ordered after.
            let out_of_order = |name: &Name, span: Option<Range<usize>>| {
                file.refuse(
                    span,
                    format!("`{}` is a file this step neither consumes nor produces, so nothing orders it after the step that makes it", from_top(name)),
                )
            };
            let word = |value: &toml_edit::Value| -> Result<Word, Refusal> {
                let text = value
                    .as_str()
                    .ok_or_else(|| file.refuse(value.span(), "a word is a string".to_string()))?;
                let word = word_of(file, text, value.span(), &kinds, &tree.variables)?;
                match unordered(word.fills(), &consumes, &produces) {
                    Some(name) => Err(out_of_order(name, value.span())),
                    None => Ok(word),
                }
            };
            let item = |value: &toml_edit::Value| -> Result<Item, Refusal> {
                let Some(list) = value.as_array() else {
                    return word(value).map(Item::Word);
                };
                let item = each_of(file, list, value.span(), &kinds, &tree.variables)?;
                match unordered(item.fills(), &consumes, &produces) {
                    Some(name) => Err(out_of_order(name, value.span())),
                    None => Ok(item),
                }
            };
            let mut run = Vec::new();
            if let Some(listed) = step.table.get("run") {
                let instructions = listed.as_array().ok_or_else(|| {
                    file.refuse(listed.span(), "`run` is a list of instructions".to_string())
                })?;
                for instruction in instructions.iter() {
                    if let Some(table) = instruction.as_inline_table() {
                        run.push(match table.contains_key("do") {
                            true => command_of(
                                file,
                                table,
                                instruction.span(),
                                &kinds,
                                &tree.variables,
                                &item,
                                &word,
                            )?,
                            false => write_of(
                                file,
                                table,
                                instruction.span(),
                                &kinds,
                                &tree.variables,
                                &word,
                            )?,
                        });
                        continue;
                    }
                    let list = instruction
                        .as_array()
                        .filter(|items| !items.is_empty())
                        .ok_or_else(|| {
                            file.refuse(
                                instruction.span(),
                                "an instruction is a command, a list of words and lists or `{ in = directory, do = items }`, or a write, `{ write = path, contents = text }`".to_string(),
                            )
                        })?;
                    let (switch, items) = items_of(
                        file,
                        list,
                        instruction.span(),
                        &kinds,
                        &tree.variables,
                        &item,
                    )?;
                    run.push(Instruction::Command {
                        switch,
                        items,
                        directory: None,
                        env: Vec::new(),
                    });
                }
            }

            // A flag is spelled as the last key of its name, so a step reading two of one spelling could not tell them apart on its command line.
            let mut spellings = BTreeMap::new();
            for name in run.iter().flat_map(Instruction::given) {
                let last = name.last().expect("a flag is named");
                if let Some(other) = spellings.insert(last, name)
                    && other != name
                {
                    return Err(file.refuse(
                        step.table.get("run").and_then(toml_edit::Item::span),
                        format!(
                            "`{}` and `{}` are both `--{last}`, and a step takes one flag of a spelling",
                            from_top(other),
                            from_top(name)
                        ),
                    ));
                }
            }

            if run.is_empty() && requires.is_empty() {
                return Err(file.refuse(
                    step.span.clone(),
                    format!(
                        "step `{}` neither runs nor requires anything",
                        from_top(&step.name)
                    ),
                ));
            }
            if requires.is_empty() && run.iter().all(|instruction| instruction.switch().is_some()) {
                return Err(file.refuse(
                    step.span.clone(),
                    format!(
                        "step `{}` does nothing where no switch is given, and would pass having run nothing",
                        from_top(&step.name)
                    ),
                ));
            }
            if !produces.is_empty() && run.iter().any(|instruction| instruction.switch().is_some())
            {
                return Err(file.refuse(
                    step.span.clone(),
                    format!(
                        "step `{}` produces a file and marks what it runs with a switch, so where none is given a file an earlier run left would pass for its own; run that command in a step of its own",
                        from_top(&step.name)
                    ),
                ));
            }

            steps.push(Step {
                name: step.name.clone(),
                description,
                requires,
                consumes,
                produces,
                run,
            });
        }
        tree.steps = steps;

        for (index, step) in tree.steps.iter().enumerate() {
            for ancestor in (0..step.name.len()).map(|length| step.name[..length].to_vec()) {
                if let Some(group) = tree.groups.get_mut(&ancestor) {
                    group.steps.push(index);
                }
            }
        }

        tree.refuse_cycles(&files, &written)?;

        Ok(tree)
    }

    /// The steps `name` stands for: itself where it is a step, every step it holds where it is a group.
    pub fn steps_of(&self, name: &[String]) -> Vec<usize> {
        match self.groups.get(name) {
            Some(group) => group.steps.clone(),
            None => self
                .steps
                .iter()
                .position(|step| step.name == name)
                .into_iter()
                .collect(),
        }
    }

    /// The steps `step` runs after: every step its requirements stand for, and the producer of each file it consumes.
    pub fn prerequisites(&self, step: usize) -> Vec<usize> {
        let step = &self.steps[step];
        let mut after = Vec::new();
        for required in &step.requires {
            for other in self.steps_of(required) {
                if !after.contains(&other) {
                    after.push(other);
                }
            }
        }
        for consumed in &step.consumes {
            let producer = self.produced[consumed].producer;
            if !after.contains(&producer) {
                after.push(producer);
            }
        }

        after
    }

    /// The flags and switches a step's instructions read.
    pub fn given_to(&self, step: usize) -> BTreeSet<Name> {
        self.steps[step]
            .run
            .iter()
            .flat_map(Instruction::given)
            .cloned()
            .collect()
    }

    /// Refuse a tool shipped in one kept as a lone executable, or in one shipped itself.
    fn refuse_tools(&self, files: &[File<'_>], written: &[Written<'_>]) -> Result<(), Refusal> {
        for tool in written {
            let file = &files[tool.file];
            let Tool::Shipped { archive, .. } = &self.tools[&tool.name] else {
                continue;
            };
            match &self.tools[archive] {
                Tool::Fetched(owner)
                    if owner
                        .downloads
                        .values()
                        .all(|published| published.shape == Shape::Tarball) => {}
                Tool::Fetched(_) => {
                    return Err(file.refuse(
                        tool.span.clone(),
                        format!("`{}` is kept as a lone executable on some host, so nothing ships beside it", from_top(archive)),
                    ));
                }
                Tool::Shipped { .. } => {
                    return Err(file.refuse(
                        tool.span.clone(),
                        format!(
                            "`{}` ships in another tool's download itself",
                            from_top(archive)
                        ),
                    ));
                }
            }
        }

        Ok(())
    }

    /// Refuse a step that runs after itself, through what it requires or consumes.
    fn refuse_cycles(&self, files: &[File<'_>], written: &[Written<'_>]) -> Result<(), Refusal> {
        #[derive(Clone, Copy, PartialEq, Eq)]
        enum Mark {
            Unvisited,
            Visiting,
            Done,
        }

        fn visit(
            tree: &Tree,
            step: usize,
            marks: &mut [Mark],
            trail: &mut Vec<usize>,
        ) -> Option<Vec<usize>> {
            match marks[step] {
                Mark::Done => return None,
                Mark::Visiting => {
                    let start = trail.iter().position(|other| *other == step).unwrap_or(0);
                    return Some(trail[start..].to_vec());
                }
                Mark::Unvisited => {}
            }

            marks[step] = Mark::Visiting;
            trail.push(step);
            for other in tree.prerequisites(step) {
                if let Some(cycle) = visit(tree, other, marks, trail) {
                    return Some(cycle);
                }
            }
            trail.pop();
            marks[step] = Mark::Done;

            None
        }

        let mut marks = vec![Mark::Unvisited; self.steps.len()];
        for step in 0..self.steps.len() {
            if let Some(cycle) = visit(self, step, &mut marks, &mut Vec::new()) {
                let first = &written[cycle[0]];
                return Err(files[first.file].refuse(
                    first.span.clone(),
                    format!(
                        "these steps run after each other: {}",
                        cycle
                            .iter()
                            .map(|step| from_top(&self.steps[*step].name))
                            .collect::<Vec<_>>()
                            .join(", ")
                    ),
                ));
            }
        }

        Ok(())
    }
}

/// The name of `key` declared under the table `scope` names.
fn scoped(scope: &[String], key: &str) -> Name {
    let mut name = scope.to_vec();
    name.push(key.to_string());
    name
}

/// A name as written: the keys from the top after its leading `.`, and `None` for one written without it.
fn resolved(text: &str) -> Option<Name> {
    text.strip_prefix('.')
        .map(|path| path.split('.').map(str::to_string).collect())
}

/// What refuses a name written without its leading `.`.
fn unrooted(text: &str) -> String {
    format!(
        "`{text}` is no path: a name is written from the top with a leading `.`, as `.group.value`"
    )
}

/// Declare `name` as a `kind`, refusing a name already declared.
fn declare(
    kinds: &mut BTreeMap<Name, Kind>,
    file: &File<'_>,
    name: &Name,
    kind: Kind,
    span: Option<Range<usize>>,
) -> Result<(), Refusal> {
    if kinds.insert(name.clone(), kind).is_some() {
        return Err(file.refuse(span, format!("`{}` is declared twice", from_top(name))));
    }

    Ok(())
}

/// The keys a value's table holds, besides which it holds none: a command whose output it is, `run`; another file's key, `read` and `key`; a flag the command line gives, `flag`, its help; a switch it gives, `switch`, its help; and the `else` of an output or a flag.
const VALUE_KEYS: [&str; 6] = ["run", "read", "key", "flag", "switch", "else"];

/// Whether `item`, at a file's top, is a value rather than a task: a string or a list of words, or a table that states no `what` and holds a value's keys alone, a `run` among them a list of words rather than of instructions.
fn valued(item: &toml_edit::Item) -> bool {
    match item.as_table_like() {
        None => {
            item.is_str()
                || item
                    .as_array()
                    .is_some_and(|words| words.iter().all(|word| word.is_str()))
        }
        Some(table) => {
            !table.is_empty()
                && table.iter().all(|(key, _)| VALUE_KEYS.contains(&key))
                && table.get("run").is_none_or(|run| {
                    run.as_array()
                        .is_some_and(|words| words.iter().all(|word| word.is_str()))
                })
        }
    }
}

/// Whether `item`, at a file's top, is a table of values: a table that is no value and holds no key of a task's, `what` among them, each of whose entries is a value or a table of values in turn, named by its path, `.app.scripts.check`. A table holding a task's key is a task, refused where it states no `what`.
fn of_values(item: &toml_edit::Item) -> bool {
    item.as_table_like().is_some_and(|table| {
        !table.is_empty()
            && !table.iter().any(|(key, _)| STEP_KEYS.contains(&key))
            && table
                .iter()
                .all(|(_, entry)| valued(entry) || of_values(entry))
    })
}

/// Declare `item`, at `name`: a value, the command line's where it is a `flag` or a `switch` and a constant of the run otherwise, or a table of values, each declared at its path below `name`.
fn values_of(
    file: &File<'_>,
    name: Name,
    item: &toml_edit::Item,
    span: Option<Range<usize>>,
    kinds: &mut BTreeMap<Name, Kind>,
    tree: &mut Tree,
) -> Result<(), Refusal> {
    if !valued(item)
        && let Some(table) = item.as_table_like()
    {
        for (key, entry) in table.iter() {
            let span = table.key(key).and_then(|key| key.span());
            values_of(file, scoped(&name, key), entry, span, kinds, tree)?;
        }

        return Ok(());
    }
    let [flag, switch] = ["flag", "switch"].map(|key| item.get(key));
    if (flag.is_some() || switch.is_some()) && name.last().is_some_and(|last| last == "help") {
        return Err(file.refuse(
            span,
            "a flag is spelled as its name, and `--help` is the command line's own".to_string(),
        ));
    }
    match (flag, switch) {
        (Some(_), _) => {
            declare(kinds, file, &name, Kind::Given, span)?;
            let given = given_of(file, item)?;
            tree.given.insert(name, given);
        }
        (None, Some(switch)) => {
            declare(kinds, file, &name, Kind::Switch, span)?;
            let help = switch_of(file, item, switch)?;
            tree.switches.insert(name, help);
        }
        (None, None) => {
            declare(kinds, file, &name, Kind::Variable, span)?;
            let variable = variable_of(file, item)?;
            tree.variables.insert(name, variable);
        }
    }

    Ok(())
}

/// Walk the table `name`: a step where it holds a step's keys, a group of steps and groups otherwise.
fn walk<'a>(
    file: &File<'_>,
    index: usize,
    name: Name,
    table: &'a dyn TableLike,
    span: Option<Range<usize>>,
    tree: &mut Tree,
    written: &mut Vec<Written<'a>>,
) -> Result<(), Refusal> {
    // A table holding tables other than a step's own is a group, whose `what` is its own; any other is a step.
    let is_step = table
        .iter()
        .any(|(key, _)| key != "what" && STEP_KEYS.contains(&key))
        || !table
            .iter()
            .any(|(key, item)| !STEP_KEYS.contains(&key) && item.is_table_like());
    if is_step {
        for (key, item) in table.iter() {
            if !STEP_KEYS.contains(&key) {
                let span = table.key(key).and_then(|key| key.span());
                return Err(file.refuse(
                    span,
                    match key {
                        "tools" => tools_at_the_top(file.top),
                        _ if item.is_table() => {
                            format!("`{key}` is a table inside a step, which holds no tables")
                        }
                        _ => format!(
                            "`{key}` is no key of a step, and a value belongs at a file's top"
                        ),
                    },
                ));
            }
        }
        written.push(Written {
            file: index,
            name,
            table,
            span,
        });
        return Ok(());
    }

    if table.is_empty() {
        return Err(file.refuse(span, format!("`{}` is empty", from_top(&name))));
    }
    let description = match table.get("what") {
        Some(item) => text_of(file, item, "what")?,
        None => {
            return Err(file.refuse(
                span,
                format!(
                    "group `{}` has no `what`, which a group states of itself",
                    from_top(&name)
                ),
            ));
        }
    };
    tree.groups.insert(
        name.clone(),
        Group {
            description,
            children: Vec::new(),
            steps: Vec::new(),
        },
    );
    for (key, item) in table.iter().filter(|(key, _)| *key != "what") {
        let span = table.key(key).and_then(|key| key.span());
        let child = item.as_table_like().ok_or_else(|| {
            file.refuse(
                span.clone(),
                format!(
                    "`{key}` is out of place: a group holds its `what` and its steps and groups"
                ),
            )
        })?;
        let child_name = scoped(&name, key);
        tree.groups
            .get_mut(&name)
            .expect("the group was just inserted")
            .children
            .push(child_name.clone());
        walk(file, index, child_name, child, item.span(), tree, written)?;
    }

    Ok(())
}

/// The string `item` holds, as the value of `key`.
fn text_of(file: &File<'_>, item: &toml_edit::Item, key: &str) -> Result<String, Refusal> {
    item.as_str()
        .map(str::to_string)
        .ok_or_else(|| file.refuse(item.span(), format!("`{key}` is a string")))
}

/// The path `item` holds, as the value of `key`, taken as it is written: one with a brace, which nothing fills there, is refused.
fn path_of(file: &File<'_>, item: &toml_edit::Item, key: &str) -> Result<String, Refusal> {
    let path = text_of(file, item, key)?;

    match path.contains('{') {
        true => Err(file.refuse(
            item.span(),
            format!("`{key}` is a path taken as it is written, where no brace is filled"),
        )),
        false => Ok(path),
    }
}

/// A string as written, with where it stands.
type Placed = (String, Option<Range<usize>>);

/// The strings of the list `item` holds, as the value of `key`, each with where it stands.
fn strings_of(
    file: &File<'_>,
    item: Option<&toml_edit::Item>,
    key: &str,
) -> Result<Vec<Placed>, Refusal> {
    let Some(item) = item else {
        return Ok(Vec::new());
    };
    let list = item
        .as_array()
        .ok_or_else(|| file.refuse(item.span(), format!("`{key}` is a list of names")))?;

    list.iter()
        .map(|value| {
            value
                .as_str()
                .map(|text| (text.to_string(), value.span()))
                .ok_or_else(|| file.refuse(value.span(), format!("`{key}` is a list of names")))
        })
        .collect()
}

/// The keys of the top's `config`, as a refusal lists them.
const SETTINGS: &str = "`download_timeout` and its `download_retries`";

/// The settings the top's `config`, `item`, holds: how long a download waits, and how often one that fails is asked again.
fn patience_of(file: &File<'_>, item: &toml_edit::Item) -> Result<Patience, Refusal> {
    let table = item.as_table_like().ok_or_else(|| {
        file.refuse(
            item.span(),
            format!("`config` is a table of the runner's settings: its {SETTINGS}"),
        )
    })?;
    if let Some((other, _)) = table
        .iter()
        .find(|(key, _)| !["download_timeout", "download_retries"].contains(key))
    {
        return Err(file.refuse(
            table.key(other).and_then(|key| key.span()),
            format!("`{other}` is no key of `config`, which holds {SETTINGS}"),
        ));
    }
    let stated = |key: &str| {
        table
            .get(key)
            .ok_or_else(|| file.refuse(item.span(), format!("`config` states its `{key}`")))
    };

    let timeout = stated("download_timeout")?;
    let seconds = timeout
        .as_integer()
        .and_then(|seconds| u64::try_from(seconds).ok())
        .filter(|&seconds| seconds > 0)
        .ok_or_else(|| {
            file.refuse(
                timeout.span(),
                "`download_timeout` is how many seconds a download may stay silent, a whole number above zero"
                    .to_string(),
            )
        })?;
    let again = stated("download_retries")?;
    let retries = again
        .as_integer()
        .and_then(|retries| u32::try_from(retries).ok())
        .ok_or_else(|| {
            file.refuse(
                again.span(),
                "`download_retries` is how many times more a download that fails is asked, a whole number"
                    .to_string(),
            )
        })?;

    Ok(Patience {
        wait: Duration::from_secs(seconds),
        stated: format!("`config.download_timeout` in `{}`", file.path),
        retries,
    })
}

/// The tool `written` declares, its URLs resolved against every declaration.
fn tool_of(
    file: &File<'_>,
    written: &Written<'_>,
    patience: &Patience,
    kinds: &BTreeMap<Name, Kind>,
    variables: &BTreeMap<Name, Variable>,
) -> Result<Tool, Refusal> {
    let table = written.table;
    let key = written.name.last().expect("a tool is named");
    let only = |allowed: &[&str]| match table.iter().find(|(key, _)| !allowed.contains(key)) {
        Some((other, _)) => Err(file.refuse(
            table.key(other).and_then(|key| key.span()),
            format!(
                "`{other}` is no key of tool `{key}`, which holds {}",
                allowed
                    .iter()
                    .map(|key| format!("`{key}`"))
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
        )),
        None => Ok(()),
    };
    if let Some(archive) = table.get("archive") {
        only(&SHIPPED_KEYS)?;
        let text = text_of(file, archive, "archive")?;
        let name = resolved(&text).ok_or_else(|| file.refuse(archive.span(), unrooted(&text)))?;
        if kinds.get(&name) != Some(&Kind::Tool) {
            return Err(file.refuse(archive.span(), format!("`{text}` is no tool")));
        }
        let path = table.get("path").ok_or_else(|| {
            file.refuse(
                written.span.clone(),
                format!("tool `{key}` ships in `{text}`, and names its `path` there"),
            )
        })?;

        return Ok(Tool::Shipped {
            archive: name,
            path: path_of(file, path, "path")?,
        });
    }

    only(&FETCHED_KEYS)?;
    let version = table.get("version").ok_or_else(|| {
        file.refuse(
            written.span.clone(),
            format!("tool `{key}` states its `version`, or the `archive` it ships in"),
        )
    })?;
    let urls = hosts_of(file, table.get("url"), "url")?;
    let sums = hosts_of(file, table.get("sha256"), "sha256")?;
    if urls.is_empty() {
        return Err(file.refuse(
            written.span.clone(),
            format!("tool `{key}` states a `url` and a `sha256` for each host it runs on"),
        ));
    }
    if let Some((triple, item)) = sums
        .iter()
        .find(|(triple, _)| !urls.iter().any(|(other, _)| other == triple))
    {
        return Err(file.refuse(
            item.span(),
            format!("`sha256.{triple}` has no `url.{triple}` beside it"),
        ));
    }
    // One place in every host's download, or a table of hosts where one lays it out otherwise.
    let paths = match table.get("path") {
        Some(item) if item.is_table_like() => Some(hosts_of(file, Some(item), "path")?),
        _ => None,
    };
    if let Some((triple, item)) = paths
        .iter()
        .flatten()
        .find(|(triple, _)| !urls.iter().any(|(other, _)| other == triple))
    {
        return Err(file.refuse(
            item.span(),
            format!("`path.{triple}` has no `url.{triple}` beside it"),
        ));
    }

    let mut downloads = BTreeMap::new();
    for (triple, item) in urls {
        let text = item
            .as_str()
            .ok_or_else(|| file.refuse(item.span(), format!("`url.{triple}` is a string")))?;
        let url = word_of(file, text, item.span(), kinds, variables)?;
        let shape = match url.0.last() {
            Some(Piece::Text(tail)) if tail.ends_with(".tar.gz") => Shape::Tarball,
            Some(Piece::Text(tail)) if tail.ends_with(".gz") => Shape::Gzipped,
            Some(Piece::Text(_)) => Shape::Bare,
            Some(Piece::Value(_) | Piece::Joined { .. }) | None => {
                return Err(file.refuse(
                    item.span(),
                    "a download's URL ends in the file it names, which a value in braces is not"
                        .to_string(),
                ));
            }
        };
        let sum = sums
            .iter()
            .find(|(other, _)| *other == triple)
            .map(|(_, item)| *item)
            .ok_or_else(|| {
                file.refuse(
                    item.span(),
                    format!("`url.{triple}` has no `sha256.{triple}` beside it"),
                )
            })?;
        let sha256 = text_of(file, sum, "sha256")?;
        if sha256.len() != 64
            || !sha256
                .chars()
                .all(|digit| matches!(digit, '0'..='9' | 'a'..='f'))
        {
            return Err(file.refuse(
                sum.span(),
                format!("`sha256.{triple}` is a SHA-256, 64 lowercase hexadecimal digits"),
            ));
        }
        let path = match (&paths, table.get("path")) {
            (Some(paths), _) => {
                let (_, path) = paths
                    .iter()
                    .find(|(other, _)| *other == triple)
                    .ok_or_else(|| {
                        file.refuse(
                            item.span(),
                            format!("`url.{triple}` has no `path.{triple}` beside it"),
                        )
                    })?;

                text_of(file, path, "path")?
            }
            (None, Some(path)) => text_of(file, path, "path")?,
            (None, None) => key.clone(),
        };
        downloads.insert(
            triple.to_string(),
            Published {
                url,
                sha256,
                shape,
                path,
            },
        );
    }

    Ok(Tool::Fetched(Fetched {
        version: text_of(file, version, "version")?,
        downloads,
        patience: patience.clone(),
    }))
}

/// The data `written` declares: its version, where it is published, what of it is kept and the digest of that, each stated once, whatever host a run is on.
fn data_of(
    file: &File<'_>,
    written: &Written<'_>,
    patience: &Patience,
    kinds: &BTreeMap<Name, Kind>,
    variables: &BTreeMap<Name, Variable>,
) -> Result<Data, Refusal> {
    let table = written.table;
    let key = written.name.last().expect("data is named");
    if let Some((other, _)) = table.iter().find(|(key, _)| !DATA_KEYS.contains(key)) {
        return Err(file.refuse(
            table.key(other).and_then(|key| key.span()),
            format!("`{other}` is no key of data `{key}`, which holds `version`, `url`, `sha256`, `path` or `files`, and `beside` where a build reads it"),
        ));
    }
    let stated = |name: &str| {
        table.get(name).ok_or_else(|| {
            file.refuse(
                written.span.clone(),
                format!("data `{key}` states its `{name}`"),
            )
        })
    };

    let url = stated("url")?;
    let text = url
        .as_str()
        .ok_or_else(|| file.refuse(url.span(), "the `url` of data is a string".to_string()))?;
    let url_word = word_of(file, text, url.span(), kinds, variables)?;
    let archive = matches!(url_word.0.last(), Some(Piece::Text(tail)) if tail.ends_with(".tar.gz"));
    let form = match (table.get("path"), table.get("files")) {
        (Some(path), None) if archive => Form::Directory(text_of(file, path, "path")?),
        (None, None) if archive => Form::Directory(String::new()),
        (Some(_), None) => {
            return Err(file.refuse(
                url.span(),
                "data kept as the `path` of an archive names the gzipped tarball in its `url`, `.tar.gz`"
                    .to_string(),
            ));
        }
        (None, Some(_)) if archive => {
            return Err(file.refuse(
                url.span(),
                "data kept as `files` names the directory they stand under in its `url`, no archive"
                    .to_string(),
            ));
        }
        (None, Some(files)) => {
            let listed = strings_of(file, Some(files), "files")?;
            if listed.is_empty() {
                return Err(file.refuse(
                    files.span(),
                    format!("data `{key}` keeps at least one of its `files`"),
                ));
            }
            for (path, span) in &listed {
                let within = !path.is_empty()
                    && path
                        .split('/')
                        .all(|part| !part.is_empty() && part != "." && part != "..");
                if !within {
                    return Err(file.refuse(
                        span.clone(),
                        format!("`{path}` is no path under the `url`: its parts are names, a `/` between them"),
                    ));
                }
            }
            Form::Files(listed.into_iter().map(|(path, _)| path).collect())
        }
        _ => {
            return Err(file.refuse(
                written.span.clone(),
                format!("data `{key}` states what is kept of it: an archive in its `url`, with the `path` kept of it or none for the whole, or its `files`, and one of them"),
            ));
        }
    };
    let sum = stated("sha256")?;
    let sha256 = text_of(file, sum, "sha256")?;
    if sha256.len() != 64
        || !sha256
            .chars()
            .all(|digit| matches!(digit, '0'..='9' | 'a'..='f'))
    {
        return Err(file.refuse(
            sum.span(),
            "the `sha256` of data is the digest of its files, 64 lowercase hexadecimal digits"
                .to_string(),
        ));
    }

    let beside = match table.get("beside") {
        Some(reader) => {
            let named = text_of(file, reader, "beside")?;
            let one = !named.is_empty() && !named.contains(['/', '\\']) && !named.starts_with('.');
            if !one {
                return Err(file.refuse(
                    reader.span(),
                    format!("`{named}` is no directory at the root: data is kept `beside` the directory whose build reads it, named by its one name at the root"),
                ));
            }
            Some(named)
        }
        None => None,
    };

    Ok(Data {
        version: text_of(file, stated("version")?, "version")?,
        url: url_word,
        form,
        sha256,
        beside,
        patience: patience.clone(),
    })
}

/// The entries of the table `item` holds under `key`, a value a host, by its triple.
fn hosts_of<'a>(
    file: &File<'_>,
    item: Option<&'a toml_edit::Item>,
    key: &str,
) -> Result<Vec<(&'a str, &'a toml_edit::Item)>, Refusal> {
    let Some(item) = item else {
        return Ok(Vec::new());
    };
    let table = item.as_table_like().ok_or_else(|| {
        file.refuse(
            item.span(),
            format!("`{key}` is a table of hosts, each by its triple, as `{key}.x86_64-unknown-linux-gnu`"),
        )
    })?;

    Ok(table.iter().collect())
}

/// The flag `item` declares, `{ flag = help, else = words }`: its help, and the words it stands for where none is given.
fn given_of(file: &File<'_>, item: &toml_edit::Item) -> Result<Given, Refusal> {
    let table = item
        .as_table_like()
        .expect("a value holding `flag` is a table");
    if let Some((key, _)) = table
        .iter()
        .find(|(key, _)| *key != "flag" && *key != "else")
    {
        return Err(file.refuse(
            table.key(key).and_then(|key| key.span()),
            format!("a flag holds its help, `flag`, and its `else`, and `{key}` is neither"),
        ));
    }
    let flag = table.get("flag").expect("a flag holds `flag`");

    Ok(Given {
        help: text_of(file, flag, "flag")?,
        else_: else_of(file, table.get("else"))?,
    })
}

/// The help of the switch `item` declares, `{ switch = help }`, which holds nothing beside it: a switch not given writes what it marks nowhere, so there is nothing for an `else` to state.
fn switch_of(
    file: &File<'_>,
    item: &toml_edit::Item,
    switch: &toml_edit::Item,
) -> Result<String, Refusal> {
    let table = item
        .as_table_like()
        .expect("a value holding `switch` is a table");
    if let Some((key, _)) = table.iter().find(|(key, _)| *key != "switch") {
        return Err(file.refuse(
            table.key(key).and_then(|key| key.span()),
            format!("a switch holds its help, `switch`, and nothing else, and `{key}` is not it"),
        ));
    }

    text_of(file, switch, "switch")
}

/// The variable `item` declares.
fn variable_of(file: &File<'_>, item: &toml_edit::Item) -> Result<Variable, Refusal> {
    if let Some(words) = written_words(file, item) {
        let words = words?;
        if words.is_empty() {
            return Err(file.refuse(
                item.span(),
                "a variable written as words holds at least one, and `else = []` is how a command's output or a flag says that none is fine".to_string(),
            ));
        }

        return Ok(Variable::Words(words));
    }

    let table = item.as_table_like().ok_or_else(|| {
        file.refuse(
            item.span(),
            "a variable is a string, a list of words, or a table saying where its value comes from"
                .to_string(),
        )
    })?;
    let text = |key: &str| -> Result<Option<String>, Refusal> {
        table
            .get(key)
            .map(|item| text_of(file, item, key))
            .transpose()
    };
    let keys = table.iter().map(|(key, _)| key).collect::<BTreeSet<_>>();
    let only = |allowed: &[&str]| -> Result<(), Refusal> {
        match keys.iter().find(|key| !allowed.contains(key)) {
            Some(key) => Err(file.refuse(
                table.key(key).and_then(|key| key.span()),
                format!("`{key}` is no key of this variable"),
            )),
            None => Ok(()),
        }
    };

    if let Some(command) = table.get("run") {
        only(&["run", "else"])?;
        let words = command
            .as_array()
            .filter(|words| !words.is_empty())
            .and_then(|_| written_words(file, command))
            .ok_or_else(|| {
                file.refuse(
                    command.span(),
                    "`run` is a command, a list of words".to_string(),
                )
            })??;
        return Ok(Variable::Output {
            command: words,
            else_: else_of(file, table.get("else"))?,
        });
    }
    if let Some(path) = table.get("read") {
        only(&["read", "key"])?;
        let path = path_of(file, path, "read")?;
        let key = text("key")?.ok_or_else(|| {
            file.refuse(
                item.span(),
                "a variable read from a file names the `key` it reads there".to_string(),
            )
        })?;
        return Ok(Variable::Read {
            path,
            key: key.split('.').map(str::to_string).collect(),
        });
    }

    Err(file.refuse(
        item.span(),
        "a variable's table is a command's output (`run`) or a key of a file (`read`)".to_string(),
    ))
}

/// The words `item` writes where it writes words, `None` where it is a table: a string is one, and a list each of its items, each holding only what the runner fills (`runner_word`).
fn written_words(file: &File<'_>, item: &toml_edit::Item) -> Option<Result<Vec<Word>, Refusal>> {
    if let Some(text) = item.as_str() {
        return Some(runner_word(file, text, item.span()).map(|word| vec![word]));
    }
    let list = item.as_array()?;

    Some(
        list.iter()
            .map(|value| {
                let text = value
                    .as_str()
                    .ok_or_else(|| file.refuse(value.span(), "a word is a string".to_string()))?;

                runner_word(file, text, value.span())
            })
            .collect(),
    )
}

/// The words a value's `else` states, where it states one: what the value stands for where a command printed nothing or the command line gave nothing, `else = []` saying that none is fine.
fn else_of(file: &File<'_>, item: Option<&toml_edit::Item>) -> Result<Option<Vec<Word>>, Refusal> {
    item.map(|item| {
        written_words(file, item).unwrap_or_else(|| {
            Err(file.refuse(
                item.span(),
                "`else` is words: a string, or a list of them".to_string(),
            ))
        })
    })
    .transpose()
}

/// The directory an instruction states, `in`, one string read from the repository's root, or `None` where it states none and so stands at the root.
fn directory_of(
    table: &toml_edit::InlineTable,
    word: &dyn Fn(&toml_edit::Value) -> Result<Word, Refusal>,
) -> Result<Option<Word>, Refusal> {
    table.get("in").map(word).transpose()
}

/// The write `table` states: the file its `write` names, under its `in` where it states one, and the `contents` it holds, each one string.
fn write_of(
    file: &File<'_>,
    table: &toml_edit::InlineTable,
    span: Option<Range<usize>>,
    kinds: &BTreeMap<Name, Kind>,
    variables: &BTreeMap<Name, Variable>,
    word: &dyn Fn(&toml_edit::Value) -> Result<Word, Refusal>,
) -> Result<Instruction, Refusal> {
    if let Some((key, _)) = table.iter().find(|(key, _)| !WRITE_KEYS.contains(key)) {
        return Err(file.refuse(
            span,
            format!("a write holds `in`, `write`, and `contents` or `template`, and `{key}` is none of them"),
        ));
    }
    let path = table.get("write").ok_or_else(|| {
        file.refuse(
            span.clone(),
            "a write names the file it writes, `write`".to_string(),
        )
    })?;
    let contents = match (table.get("contents"), table.get("template")) {
        (Some(contents), None) => word(contents)?,
        (None, Some(template)) => template_of(file, template, kinds, variables)?,
        _ => {
            return Err(file.refuse(
                span,
                "a write holds what it writes as its `contents` or as a `template`, one of the two"
                    .to_string(),
            ));
        }
    };

    Ok(Instruction::Write {
        path: word(path)?,
        contents,
        directory: directory_of(table, word)?,
    })
}

/// What a command's list holds: the switch it is marked with, where its first string is that mark ([`marked_with`]), and its items, at least one.
fn items_of(
    file: &File<'_>,
    list: &Array,
    span: Option<Range<usize>>,
    kinds: &BTreeMap<Name, Kind>,
    variables: &BTreeMap<Name, Variable>,
    item: &dyn Fn(&toml_edit::Value) -> Result<Item, Refusal>,
) -> Result<(Option<Name>, Vec<Item>), Refusal> {
    let (switch, held) = marked_with(file, list, span, kinds, variables)?;
    let items = held.into_iter().map(item).collect::<Result<_, _>>()?;

    Ok((switch, items))
}

/// A command written as a table: its items, `do`; the directory it runs in, `in`, read from the repository's root as every path a step states is; and the environment it sets, `env`, a table of names, each value one string.
fn command_of(
    file: &File<'_>,
    table: &toml_edit::InlineTable,
    span: Option<Range<usize>>,
    kinds: &BTreeMap<Name, Kind>,
    variables: &BTreeMap<Name, Variable>,
    item: &dyn Fn(&toml_edit::Value) -> Result<Item, Refusal>,
    word: &dyn Fn(&toml_edit::Value) -> Result<Word, Refusal>,
) -> Result<Instruction, Refusal> {
    if let Some((key, _)) = table.iter().find(|(key, _)| !COMMAND_KEYS.contains(key)) {
        return Err(file.refuse(
            span,
            format!(
                "a command holds its items, `do`, where it runs, `in`, and its environment, `env`, and `{key}` is none of them"
            ),
        ));
    }
    let list = table
        .get("do")
        .and_then(toml_edit::Value::as_array)
        .filter(|items| !items.is_empty())
        .ok_or_else(|| {
            file.refuse(
                span.clone(),
                "a command's `do` is its items, a list of strings and lists".to_string(),
            )
        })?;
    let (switch, items) = items_of(file, list, span.clone(), kinds, variables, item)?;

    let env = match table.get("env") {
        None => Vec::new(),
        Some(env) => env
            .as_inline_table()
            .ok_or_else(|| {
                file.refuse(
                    env.span(),
                    "a command's `env` is a table of names and their values, `{ NAME = \"value\" }`"
                        .to_string(),
                )
            })?
            .iter()
            .map(|(name, value)| match name.contains('{') {
                true => Err(file.refuse(
                    value.span(),
                    format!(
                        "`{name}` names a variable of the environment, where no brace is filled"
                    ),
                )),
                false => Ok((name.to_string(), word(value)?)),
            })
            .collect::<Result<_, Refusal>>()?,
    };

    Ok(Instruction::Command {
        switch,
        items,
        directory: directory_of(table, word)?,
        env,
    })
}

/// A variable's word as written: its text and the values the runner fills, `{!name}`, and no name of the tree's, so a variable is a constant of the run whatever step reads it, and no variable reads another.
fn runner_word(file: &File<'_>, text: &str, span: Option<Range<usize>>) -> Result<Word, Refusal> {
    if text
        .match_indices('{')
        .any(|(open, _)| !text[open + 1..].starts_with('!'))
    {
        return Err(file.refuse(
            span,
            format!("`{text}` names a value of the tree, where a variable's words hold only what the runner fills, `{{!name}}`"),
        ));
    }

    word_of(file, text, span, &BTreeMap::new(), &BTreeMap::new())
}

/// A piece of a string as read, before what holds the string says whether a list's mark may stand there.
enum Lexed {
    Piece(Piece),
    /// `{.x[]}`, which stands in a list alone.
    Mark(Fill),
    /// `{.x?}`, which stands first in a list, or in a command, and is all its string holds.
    Switch(Name),
}

/// What `text` writes, its braces resolved in `file`'s scope ([`braced`]).
fn lexed(
    file: &File<'_>,
    text: &str,
    span: Option<Range<usize>>,
    kinds: &BTreeMap<Name, Kind>,
    variables: &BTreeMap<Name, Variable>,
) -> Result<Vec<Lexed>, Refusal> {
    let refuse = |message: String| file.refuse(span.clone(), message);

    let mut lexed = Vec::new();
    let mut rest = text;
    while let Some(open) = rest.find('{') {
        if open > 0 {
            lexed.push(Lexed::Piece(Piece::Text(rest[..open].to_string())));
        }
        let close = rest[open..]
            .find('}')
            .map(|close| open + close)
            .ok_or_else(|| refuse(format!("`{text}` opens a brace it does not close")))?;
        lexed.push(braced(
            file,
            &rest[open + 1..close],
            kinds,
            variables,
            &refuse,
        )?);
        rest = &rest[close + 1..];
    }
    if rest.contains('}') {
        return Err(refuse(format!("`{text}` closes a brace it did not open")));
    }
    if !rest.is_empty() {
        lexed.push(Lexed::Piece(Piece::Text(rest.to_string())));
    }

    Ok(lexed)
}

/// The word `text` writes, its braces resolved in `file`'s scope: one word, so a list's mark is refused in it.
fn word_of(
    file: &File<'_>,
    text: &str,
    span: Option<Range<usize>>,
    kinds: &BTreeMap<Name, Kind>,
    variables: &BTreeMap<Name, Variable>,
) -> Result<Word, Refusal> {
    lexed(file, text, span.clone(), kinds, variables)?
        .into_iter()
        .map(|lexed| match lexed {
            Lexed::Piece(piece) => Ok(piece),
            Lexed::Mark(fill) => Err(file.refuse(
                span.clone(),
                format!(
                    "`{{{}[]}}` marks the value a list is written once for each word of, and stands in a list alone: `[\"{text}\"]`",
                    fill.written()
                ),
            )),
            Lexed::Switch(name) => Err(file.refuse(span.clone(), misplaced(&name))),
        })
        .collect::<Result<_, _>>()
        .map(Word)
}

/// The refusal of the switch `name`'s mark where it is not the whole of the first string of a list or a command.
fn misplaced(name: &Name) -> String {
    let mark = marking(&Fill::Switch(name.clone()));
    format!(
        "`{mark}` marks what is written only where `--{}` is given, and is the first string of the list or the command it marks, with nothing beside it: `[\"{mark}\", …]`",
        name.last().expect("a switch is named")
    )
}

/// The switch `list` is marked with, where its first string is that mark and nothing else, `["{.x?}", …]`, and what it holds beside the mark, at least one item.
fn marked_with<'a>(
    file: &File<'_>,
    list: &'a Array,
    span: Option<Range<usize>>,
    kinds: &BTreeMap<Name, Kind>,
    variables: &BTreeMap<Name, Variable>,
) -> Result<(Option<Name>, Vec<&'a toml_edit::Value>), Refusal> {
    let mut held = list.iter().collect::<Vec<_>>();
    let Some(first) = held.first().filter(|first| first.is_str()) else {
        return Ok((None, held));
    };
    let text = first.as_str().expect("the first item is a string");
    let lexed = lexed(file, text, first.span(), kinds, variables)?;
    let [Lexed::Switch(name)] = lexed.as_slice() else {
        return Ok((None, held));
    };
    held.remove(0);
    if held.is_empty() {
        return Err(file.refuse(
            span,
            format!(
                "a list marked `{}` holds what is written where it is given, and this one holds nothing",
                marking(&Fill::Switch(name.clone()))
            ),
        ));
    }

    Ok((Some(name.clone()), held))
}

/// The list a command holds, `["--package", "{.app.package[]}"]`: its strings, each the words around the places it marks, and the one value it marks, `{.x[]}`, however many times it marks it, or the switch it is marked with, `{.x?}`.
fn each_of(
    file: &File<'_>,
    list: &Array,
    span: Option<Range<usize>>,
    kinds: &BTreeMap<Name, Kind>,
    variables: &BTreeMap<Name, Variable>,
) -> Result<Item, Refusal> {
    let (switch, held) = marked_with(file, list, span.clone(), kinds, variables)?;
    let mut value = switch.map(Fill::Switch);
    let mut words = Vec::new();
    for entry in held {
        let text = entry.as_str().ok_or_else(|| {
            file.refuse(
                entry.span(),
                "a list in a command holds strings, and nothing nested".to_string(),
            )
        })?;
        let mut around = vec![Vec::new()];
        for lexed in lexed(file, text, entry.span(), kinds, variables)? {
            match lexed {
                Lexed::Piece(piece) => around
                    .last_mut()
                    .expect("a word stands before every mark")
                    .push(piece),
                Lexed::Mark(fill) => {
                    if let Some(marked) = value.as_ref().filter(|marked| **marked != fill) {
                        return Err(file.refuse(
                            entry.span(),
                            format!(
                                "a list is marked once, and this one marks `{}` and `{}`",
                                marking(marked),
                                marking(&fill)
                            ),
                        ));
                    }
                    value = Some(fill);
                    around.push(Vec::new());
                }
                Lexed::Switch(name) => {
                    return Err(file.refuse(entry.span(), misplaced(&name)));
                }
            }
        }
        words.push(Marked {
            around: around.into_iter().map(Word).collect(),
        });
    }
    let value = value.ok_or_else(|| {
        file.refuse(
            span,
            "a list in a command is written where the switch it is marked with is given, `{.x?}`, or once for each word of the value it marks, `{.x[]}`, and this one marks none".to_string(),
        )
    })?;

    Ok(Item::Each { value, words })
}

/// What one pair of braces stands for, `written` being what stands between them, in a string or a template alike: `{.x}` the one word the value is, refused here where the files say it is any other number of words and otherwise where a run fills it; `{.x[, ]}` its words joined by what the brackets hold; `{.x[]}` a list's mark; and `{.x?}` a switch's.
fn braced(
    file: &File<'_>,
    written: &str,
    kinds: &BTreeMap<Name, Kind>,
    variables: &BTreeMap<Name, Variable>,
    refuse: &dyn Fn(String) -> Refusal,
) -> Result<Lexed, Refusal> {
    if let Some(name) = written.strip_suffix('?') {
        return match fill_of(file, name, kinds, refuse)? {
            Fill::Switch(name) => Ok(Lexed::Switch(name)),
            _ => Err(refuse(format!(
                "`{{{written}}}` marks what is written where a switch is given, and `{name}` is no switch"
            ))),
        };
    }
    // A switch is given or not, and has no words for any other form to stand for.
    let valued = |name: &str| match fill_of(file, name, kinds, refuse)? {
        Fill::Switch(switch) => Err(refuse(format!(
            "`{name}` is a switch, which has no value: `[\"{}\", …]` is written where it is given",
            marking(&Fill::Switch(switch))
        ))),
        fill => Ok(fill),
    };
    let Some((name, bracketed)) = written.split_once('[') else {
        let fill = valued(written)?;
        return match counted(&fill, variables) {
            Some(count) if count != 1 => Err(refuse(not_one_word(&fill, count))),
            _ => Ok(Lexed::Piece(Piece::Value(fill))),
        };
    };
    let between = bracketed.strip_suffix(']').ok_or_else(|| {
        refuse(format!(
            "`{{{written}}}` opens a bracket that does not close where the braces do"
        ))
    })?;
    let fill = valued(name)?;

    Ok(match between {
        "" => Lexed::Mark(fill),
        _ => Lexed::Piece(Piece::Joined {
            value: fill,
            between: between.to_string(),
        }),
    })
}

/// How many words `fill` stands for, where the files say: a value the runner fills, a produced file, a tool and data are one each, and a command's output, a flag and a switch are what the run makes them.
fn counted(fill: &Fill, variables: &BTreeMap<Name, Variable>) -> Option<usize> {
    match fill {
        Fill::Variable(name) => variables.get(name).and_then(Variable::counted),
        Fill::Given(_) | Fill::Switch(_) => None,
        Fill::Filled(_) | Fill::Produced(_) | Fill::Tool(_) | Fill::Data(_) => Some(1),
    }
}

/// The produced file among `fills` that a step neither consumes nor produces, so that nothing orders the step after the one that makes it.
fn unordered<'a>(
    mut fills: impl Iterator<Item = &'a Fill>,
    consumes: &[Name],
    produces: &[Name],
) -> Option<&'a Name> {
    fills.find_map(|fill| match fill {
        Fill::Produced(name) if !consumes.contains(name) && !produces.contains(name) => Some(name),
        _ => None,
    })
}

/// The value braces hold, `written` being what stands between them, in a word or a template alike: a value the runner fills where it opens with `!`, and otherwise the name of a variable, a given value, a tool, data or a produced file, read from the top.
fn fill_of(
    file: &File<'_>,
    written: &str,
    kinds: &BTreeMap<Name, Kind>,
    refuse: &dyn Fn(String) -> Refusal,
) -> Result<Fill, Refusal> {
    match written.strip_prefix('!') {
        Some(filled) if file.setting.filled.contains_key(filled) => {
            Ok(Fill::Filled(filled.to_string()))
        }
        Some(filled) => Err(refuse(format!(
            "`!{filled}` is no value the runner fills, which are {}",
            file.setting
                .filled
                .keys()
                .map(String::as_str)
                .map(|name| format!("`!{name}`"))
                .collect::<Vec<_>>()
                .join(", ")
        ))),
        None => {
            let name = resolved(written).ok_or_else(|| refuse(unrooted(written)))?;
            match kinds.get(&name) {
                Some(Kind::Variable) => Ok(Fill::Variable(name)),
                Some(Kind::Given) => Ok(Fill::Given(name)),
                Some(Kind::Switch) => Ok(Fill::Switch(name)),
                Some(Kind::Produced) => Ok(Fill::Produced(name)),
                Some(Kind::Tool) => Ok(Fill::Tool(name)),
                Some(Kind::Data) => Ok(Fill::Data(name)),
                Some(Kind::Task) => Err(refuse(format!(
                    "`{written}` is a step or group, which has no value"
                ))),
                None => Err(refuse(format!("`{written}` names nothing"))),
            }
        }
    }
}

/// The template `value` names, a file read from the root, as one string: its text with each value it holds filled, written as the task files write one in a string ([`braced`]), `{.path}` or `{!name}` up to the next `}`, and every other brace kept as text, since a template is a file of another language whose braces are its own.
fn template_of(
    file: &File<'_>,
    value: &toml_edit::Value,
    kinds: &BTreeMap<Name, Kind>,
    variables: &BTreeMap<Name, Variable>,
) -> Result<Word, Refusal> {
    let path = value.as_str().ok_or_else(|| {
        file.refuse(
            value.span(),
            "a write's `template` is the path of a template, a string".to_string(),
        )
    })?;
    let refuse =
        |message: String| file.refuse(value.span(), format!("the template `{path}`: {message}"));
    let text = fs::read_to_string(file.setting.root.join(path))
        .map_err(|error| refuse(error.to_string()))?;

    let mut pieces = Vec::new();
    let mut rest = text.as_str();
    while let Some((open, _)) = rest
        .match_indices('{')
        .find(|(at, _)| matches!(rest.as_bytes().get(at + 1), Some(b'.' | b'!')))
    {
        if open > 0 {
            pieces.push(Piece::Text(rest[..open].to_string()));
        }
        let close = rest[open..]
            .find('}')
            .map(|close| open + close)
            .ok_or_else(|| refuse("a value opens with no `}` to close it".to_string()))?;
        match braced(file, &rest[open + 1..close], kinds, variables, &refuse)? {
            Lexed::Piece(piece) => pieces.push(piece),
            Lexed::Mark(fill) => {
                return Err(refuse(format!(
                    "`{{{}[]}}` marks the value a list is written once for each word of, and a template is one string",
                    fill.written()
                )));
            }
            Lexed::Switch(name) => return Err(refuse(misplaced(&name))),
        }
        rest = &rest[close + 1..];
    }
    if !rest.is_empty() {
        pieces.push(Piece::Text(rest.to_string()));
    }

    Ok(Word(pieces))
}
