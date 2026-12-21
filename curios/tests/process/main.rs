//! What the built `curios` does as a process: each module a command or a concern of the command line, driven through `CARGO_BIN_EXE_curios` with arguments, standard input and a project on disk, and read back by what it leaves: its streams and its exit code, the files it writes, and what it answers over loopback where it serves.
//!
//! One target rather than one a file: Cargo links a binary for each integration test target, each linking every dependency it names, so an edit beneath `curios` would link each of them again. nextest still runs each test in a process of its own.

mod bundle;
mod check;
mod cli;
mod curate;
mod document;
mod format;
mod harness_cli;
mod payload;
mod profile;
mod run;
mod serve;
mod wonder;
