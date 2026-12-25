//! A runner of task files: TOML files stating every step a repository runs, read and run by rules that would hold for any repository.
//!
//! **The files are the plan, and this library holds the rules.** Every fact about what a repository runs — each step's commands, what it requires and consumes, the files it produces, the values its commands share, the tools they run and where each is fetched from — is written in the task files, and `tree` reads them, refusing before anything runs whatever is out of place or names nothing. What is left here holds for any such tree: [`schedule()`] takes what was asked and everything it runs after, in the order the files write them, `runner` performs the steps and reports each, `values` fills a command's braces, `launch` says what a command's words launch, `tools` keeps the tools the steps name, and `cli` reads the command line off the tree.
//!
//! **What the library knows of a repository, it is handed.** A program running a repository's steps reads its task files and builds its [`Setting`] — the root, the runner's own directory and the name its downloads are kept under, the command's name and version, the values it fills, the host, and the programs a first word launches — and hands both over: [`Tree::parse`] reads the files in the setting, [`command`] reads the command line off the tree, and [`perform`] runs what it asked for. Nothing here names a repository, a build tool or a language.

mod setting;
pub use setting::Setting;

mod commands;
pub use commands::ask;
use commands::*;

mod launch;
use launch::*;

mod refusal;
pub use refusal::{Place, Refusal};

mod download;
pub use download::Patience;
use download::*;

mod tree;
use tree::*;
pub use tree::{
    Data, Fetched, Fill, Form, Given, Group, Instruction, Item, Marked, Name, Piece, Produced,
    Published, Shape, Step, Tool, Tree, Variable, Word, dotted, spelled,
};

mod values;
pub use values::GivenValues;
use values::*;

mod tools;
use tools::*;

mod schedule;
pub use schedule::schedule;

mod runner;
pub use runner::perform;

mod cli;
pub use cli::{Asked, asked, command};

#[cfg(test)]
mod test_support;
