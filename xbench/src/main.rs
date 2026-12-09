//! The benchmark bench, as a cargo subcommand, and the records it has filed, each a TOML file under `xbench/records/<measurement>/` that the build embeds.
//!
//! `cargo xbench measure cross_language_measurements` builds Curios and Rust on every workload of the corpus, holds all three contestants to the answers those workloads are known to have, times them interleaved, and files the sitting as the next record of the cross-language measurement; `cargo xbench measure <NAME>` takes any other, one of the bench's [`measurements`], by its name, sitting it a process a group in the build the bench runs as. `cargo xbench sit <NAME>` takes one once in this process and files no record, and with `--profile <PATH>` writes Perfetto's trace of the whole taking, which is read and never cited. `cargo xbench report <MEASUREMENT>` computes what a measurement's records say; it runs anywhere.
//!
//! It reads in the order a sitting uses it:
//!
//! - [`held`] holds every tool to the pin the file that owns it states, before anything is built.
//! - [`capture`] asks the host where the record is being taken.
//! - [`cross_language_sitting`] builds the contestants, holds them to the answers their workloads are known to have, times them interleaved, and files a [`Record`]; [`measurement_sitting`] sits a measurement in the bench's own executable, a process a group, each a taking of [`taken_once`].
//! - [`report()`] and [`figures_report`] compute every median, span, ratio and refusal from the records, since none of them is stored.
//!
//! What a sitting files and a measurement prints:
//!
//! - [`Record`] is one sitting of one measurement, every figure's readings by group and everything the sitting was taken under, with [`Platform`] the host's account of where.
//! - [`Line`] is one reading as a measurement prints it, under [`PREFIX`].
//! - [`read`], [`turn`] and [`phase`] are the harness: a reading named, contestants interleaved, and a phase run under the recorder inside a span of its own, read as that span's figures, which [`Aggregate`] adds up as the recorder hands it each record.

#[cfg(test)]
mod tests;

mod platform;
use platform::*;

mod record;
use record::*;
// A measure is reachable through the conversions its serde form names, and a gating through a measure's, so both are named where they pass.
pub use record::{Gated, Measure};

mod lines;
use lines::*;

mod aggregate;
use aggregate::*;

mod harness;
use harness::*;

mod pins;
use pins::*;

mod sitting;
use sitting::*;

mod cross_language;
use cross_language::*;

mod measurements;
use measurements::*;

mod runner;
use runner::*;

mod report;
use report::*;

use {
    clap::{Parser, Subcommand},
    curios_profile::CountingAllocator,
    std::{path::PathBuf, process::ExitCode},
};

// A program installs the counting allocator, and the bench is the one its measurements run in: what they read of memory is what it counts.
#[global_allocator]
static ALLOCATOR: CountingAllocator = CountingAllocator;

include!(concat!(env!("OUT_DIR"), "/filed.rs"));

/// The build the bench runs as, Cargo's name for the profile its build script was handed: what each record it files states it was sat in.
const BUILT: &str = env!("XBENCH_BUILT");

/// The cross-language measurement's name, the one the bench takes in the process it was asked in: every other is sat a process a group.
const CROSS_LANGUAGE: &str = "cross_language_measurements";

/// Refuse `measurement` where the bench takes none by that name: neither the cross-language measurement nor one its table names.
fn taken(measurement: &str) -> Result<(), String> {
    match measurement {
        CROSS_LANGUAGE => Ok(()),
        _ => measurement_named(measurement).map(|_| ()),
    }
}

/// Every record of `measurement` filed, oldest first: a record's number is its index here and its file's name. A name the bench takes no measurement by is refused rather than answered with no records.
///
/// A measurement begins with none, as the board began with no ticket. A record is filed by the sitting that took it, never written by hand, and the ones a vanished harness took are not carried in: none was taken under a protocol this bench records, so none could be compared with a record taken now.
fn records(measurement: &str) -> Result<Vec<Record>, String> {
    taken(measurement)?;

    FILED
        .iter()
        .filter(|(filed, _)| *filed == measurement)
        .flat_map(|(_, texts)| texts.iter())
        .enumerate()
        .map(|(number, text)| {
            Record::read(text)
                .map_err(|why| format!("record {number:02} of {measurement} is malformed: {why}"))
        })
        .collect()
}

#[derive(Debug, Parser)]
#[command(
    name = "cargo xbench",
    bin_name = "cargo xbench",
    version,
    about = "The benchmark bench",
    help_template = "\
{name} {version}
{about-with-newline}
{usage-heading} {usage}

{all-args}{after-help}"
)]
struct Cli {
    #[command(subcommand)]
    command: Bench,
}

#[derive(Debug, Subcommand)]
enum Bench {
    #[command(about = "Take a sitting of a measurement and file it as its next record")]
    Measure {
        #[arg(
            value_name = "MEASUREMENT",
            help = "The measurement to take: `cross_language_measurements`, Curios and Rust on the corpus, or another of the bench's by its name"
        )]
        measurement: String,
    },

    #[command(
        about = "Take a measurement once in this process, printing its readings, and file no record"
    )]
    Sit {
        #[arg(value_name = "MEASUREMENT", help = "The measurement to take")]
        measurement: String,
        #[arg(
            long,
            value_name = "PATH",
            help = "Write a Perfetto trace of the whole taking to PATH"
        )]
        profile: Option<PathBuf>,
    },

    #[command(about = "Print what a measurement's records say, or one record in full")]
    Report {
        #[arg(
            value_name = "MEASUREMENT",
            help = "The measurement whose records to read"
        )]
        measurement: String,
        #[arg(value_name = "RECORD", help = "The record to print in full")]
        record: Option<usize>,
    },
}

fn main() -> ExitCode {
    let outcome = match Cli::parse().command {
        // The next record is numbered after the ones already filed, which is something only the binary knows.
        Bench::Measure { measurement } => {
            records(&measurement).and_then(|filed| match measurement.as_str() {
                CROSS_LANGUAGE => cross_language_sitting(filed.len()),
                _ => measurement_sitting(&measurement, filed.len()),
            })
        }
        Bench::Sit {
            measurement,
            profile,
        } => measurement_named(&measurement)
            .and_then(|measurement| taken_once(measurement, profile.as_deref())),
        Bench::Report {
            measurement,
            record: None,
        } => records(&measurement).map(|filed| match measurement.as_str() {
            CROSS_LANGUAGE => print!("{}", report(&filed)),
            _ => print!("{}", figures_report(&measurement, &filed)),
        }),
        Bench::Report {
            measurement,
            record: Some(number),
        } => records(&measurement).and_then(|filed| {
            match (filed.get(number), measurement.as_str()) {
                (Some(record), CROSS_LANGUAGE) => {
                    print!("{}", one(number, record));
                    Ok(())
                }
                (Some(record), _) => {
                    print!("{}", figures_one(number, record));
                    Ok(())
                }
                (None, _) => Err(format!("there is no record {number:02} of {measurement}")),
            }
        }),
    };

    match outcome {
        Ok(()) => ExitCode::SUCCESS,
        Err(why) => {
            eprintln!("{why}");
            ExitCode::FAILURE
        }
    }
}
