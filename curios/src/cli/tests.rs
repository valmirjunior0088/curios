//! The boundary between compiler options, the optional subject and opaque program arguments.

use {
    super::*,
    curios_core::DEFAULT_BUDGET,
    curios_pipeline::UnitRung,
    std::{iter, path::Path},
};

fn run(words: &[&str]) -> (Option<String>, Vec<OsString>, Elaboration) {
    let cli = Cli::try_parse_from(iter::once("curios").chain(words.iter().copied())).unwrap();
    let Mode::Run {
        subject,
        args,
        elaboration,
        ..
    } = cli.mode
    else {
        panic!("the fixture names run");
    };
    (subject, args, elaboration)
}

/// `wonder`'s query on a line that parses.
fn wonder(words: &[&str]) -> Query {
    let cli = Cli::try_parse_from(iter::once("curios").chain(words.iter().copied())).unwrap();
    let Mode::Wonder { query, .. } = cli.mode else {
        panic!("the fixture names wonder");
    };
    query
}

/// `--stage` alone asks for a program's rung whole, and beside `--name` it is a view of the declaration, its part of the rung.
#[test]
fn a_stage_is_a_query_alone_and_a_view_beside_a_name() {
    assert!(matches!(
        wonder(&["wonder", "--stage", "core"]),
        Query::Stage(Rung::Unit(UnitRung::Core))
    ));
    assert!(matches!(
        wonder(&["wonder", "--name", "/std/Bool/not", "--stage", "core"]),
        Query::Name(_, Some(View::Stage(Rung::Unit(UnitRung::Core))))
    ));
}

/// `--target` and `--port` are `run`'s before the subject, and the program's after it, as every option is.
#[test]
fn a_target_and_a_port_before_the_subject_are_the_commands_own() {
    let parsed = |words: &[&str]| {
        let cli = Cli::try_parse_from(iter::once("curios").chain(words.iter().copied())).unwrap();
        let Mode::Run {
            target,
            port,
            subject,
            args,
            ..
        } = cli.mode
        else {
            panic!("the fixture names run");
        };

        (target.0, port, subject, args)
    };

    assert_eq!(
        parsed(&[
            "run", "--target", "browser", "--port", "8001", "serve", "--port", "9"
        ]),
        (
            Target::Browser,
            Some(8001),
            Some("serve".to_string()),
            vec![OsString::from("--port"), OsString::from("9")]
        )
    );
    assert_eq!(parsed(&["run", "serve"]).0, Target::Native);
}

/// `test` takes `--target` and `--port` as `run` does, before its subject, beside its own `--filter`.
#[test]
fn test_takes_a_target_and_a_port_before_its_subject() {
    let cli = Cli::try_parse_from([
        "curios", "test", "--target", "browser", "--port", "0", "--filter", "/x", "app",
    ])
    .unwrap();
    let Mode::Test {
        target,
        port,
        filter,
        subject,
        ..
    } = cli.mode
    else {
        panic!("the fixture names test");
    };

    assert_eq!(
        (target.0, port, filter, subject),
        (
            Target::Browser,
            Some(0),
            vec!["/x".to_string()],
            Some("app".to_string())
        )
    );
}

#[test]
fn the_subject_and_program_arguments_follow_one_boundary() {
    for (words, subject, arguments) in [
        (vec!["run"], None, vec![]),
        (vec!["run", "--"], None, vec![]),
        (vec!["run", "serve"], Some("serve"), vec![]),
        (
            vec!["run", "scratch.crs", "--port", "8080"],
            Some("scratch.crs"),
            vec!["--port", "8080"],
        ),
        (vec!["run", "--", "mock"], None, vec!["mock"]),
        (vec!["run", "--", "--help"], None, vec!["--help"]),
        (vec!["run", "--", "--", "mock"], None, vec!["--", "mock"]),
        (vec!["run", "-", "--", "mock"], Some("-"), vec!["mock"]),
        (vec!["run", "serve", "--"], Some("serve"), vec![]),
        (
            vec!["run", "serve", "--", "--help"],
            Some("serve"),
            vec!["--help"],
        ),
        (
            vec!["run", "serve", "--", "--", "mock"],
            Some("serve"),
            vec!["--", "mock"],
        ),
        (
            vec!["run", "serve", "arg", "--", "later"],
            Some("serve"),
            vec!["arg", "--", "later"],
        ),
        (
            vec![
                "run",
                "serve",
                "--help",
                "--version",
                "--budget",
                "0",
                "--manifest",
                "elsewhere",
            ],
            Some("serve"),
            vec![
                "--help",
                "--version",
                "--budget",
                "0",
                "--manifest",
                "elsewhere",
            ],
        ),
        (vec!["run", "serve", ""], Some("serve"), vec![""]),
    ] {
        let (actual_subject, args, elaboration) = run(&words);
        assert_eq!(actual_subject.as_deref(), subject, "{words:?}");
        assert_eq!(
            args,
            arguments.iter().map(OsString::from).collect::<Vec<_>>(),
            "{words:?}"
        );
        assert_eq!(elaboration.budget, DEFAULT_BUDGET);
        assert!(elaboration.manifest.manifest.is_none());
    }
}

#[test]
fn compiler_options_are_read_only_before_the_program_tail() {
    let (subject, args, elaboration) = run(&[
        "run",
        "--budget",
        "5",
        "--manifest",
        "app/curios.toml",
        "serve",
        "--budget",
        "0",
    ]);
    assert_eq!(subject.as_deref(), Some("serve"));
    assert_eq!(args, ["--budget", "0"]);
    assert_eq!(elaboration.budget, 5);
    assert_eq!(
        elaboration.manifest.manifest,
        Some(PathBuf::from("app/curios.toml"))
    );

    let (subject, args, elaboration) = run(&["run", "--budget=5", "--", "--budget", "0"]);
    assert!(subject.is_none());
    assert_eq!(args, ["--budget", "0"]);
    assert_eq!(elaboration.budget, 5);

    let (subject, args, _) = run(&["run", "--manifest=--", "serve"]);
    assert_eq!(subject.as_deref(), Some("serve"));
    assert!(args.is_empty());
}

#[test]
fn compiler_failures_and_help_still_belong_to_the_prefix() {
    for (words, kind) in [
        (
            vec!["curios", "run", "--budgte", "5"],
            ErrorKind::UnknownArgument,
        ),
        (vec!["curios", "run", "--mock"], ErrorKind::UnknownArgument),
        (vec!["curios", "run", "--budget"], ErrorKind::InvalidValue),
        (
            vec!["curios", "run", "--budget", "many"],
            ErrorKind::ValueValidation,
        ),
        (vec!["curios", "run", "--manifest"], ErrorKind::InvalidValue),
        (vec!["curios", "run", "--help"], ErrorKind::DisplayHelp),
        (vec!["curios", "--help"], ErrorKind::DisplayHelp),
        (vec!["curios", "--version"], ErrorKind::DisplayVersion),
    ] {
        assert_eq!(
            Cli::try_parse_from(words.clone()).unwrap_err().kind(),
            kind,
            "{words:?}"
        );
    }
}

#[test]
fn help_describes_the_optional_subject_and_program_tail() {
    let error = Cli::try_parse_from(["curios", "run", "--help"]).unwrap_err();
    let help = error.to_string();
    assert!(help.contains("curios run [OPTIONS] [SUBJECT] [ARGS]..."));
    assert!(help.contains(&RUN.subject_help()));
    assert!(help.contains("begin with `--` to omit SUBJECT"));
    Cli::command().debug_assert();
}

#[cfg(unix)]
#[test]
fn program_arguments_remain_opaque_while_subjects_require_utf8() {
    use std::os::unix::ffi::OsStringExt;

    let raw = OsString::from_vec(vec![0xff, 0xfe]);
    for prefix in [
        vec!["curios", "run", "--"],
        vec!["curios", "run", "serve"],
        vec!["curios", "run", "serve", "--"],
    ] {
        let words = prefix
            .iter()
            .map(OsString::from)
            .chain(iter::once(raw.clone()));
        let cli = Cli::try_parse_from(words).unwrap();
        let Mode::Run { args, .. } = cli.mode else {
            unreachable!()
        };
        assert_eq!(args.as_slice(), std::slice::from_ref(&raw));
    }
    let error = Cli::try_parse_from(["curios".into(), "run".into(), raw]).unwrap_err();
    assert_eq!(error.kind(), ErrorKind::InvalidUtf8);
}

#[test]
fn profiling_is_global_until_the_program_tail_starts() {
    for words in [
        vec![
            "curios",
            "--profile",
            "trace",
            "run",
            "serve",
            "--profile",
            "guest",
        ],
        vec![
            "curios",
            "run",
            "--profile",
            "trace",
            "--",
            "--profile",
            "guest",
        ],
    ] {
        let cli = Cli::try_parse_from(words).unwrap();
        assert!(
            matches!(&cli.recording, Some(Recording::Profile(stream)) if stream.as_path() == Path::new("trace")),
            "{:?}",
            cli.recording
        );
        let Mode::Run { args, .. } = cli.mode else {
            unreachable!()
        };
        assert_eq!(args, ["--profile", "guest"]);
    }
}

/// A line that does not parse is refused as a report: its tag, what was written and what would have been taken, read off what the parser kept of its own refusal, then the command whose help says what it takes, down to the innermost the line names, and the word the refusal is about.
#[test]
fn a_line_that_does_not_parse_is_refused_as_a_report() {
    for (words, expected) in [
        (
            vec!["curios", "rnu"],
            "unknown command\n│  `rnu` is no command of `curios`\n│  the nearest: `run`\n├─ try; curios --help\n└─ [error] rnu",
        ),
        (
            vec!["curios", "frobnicate"],
            "unknown command\n│  `frobnicate` is no command of `curios`\n├─ try; curios --help\n└─ [error] frobnicate",
        ),
        (
            vec!["curios", "wonder", "--stag", "core"],
            "unknown flag\n│  `--stag` is no flag of `curios wonder`\n│  the nearest: `--stage`\n├─ try; curios wonder --help\n└─ [error] --stag",
        ),
        (
            vec!["curios", "run", "--colour", "x"],
            "unknown flag\n│  `--colour` is no flag of `curios run`\n│  the nearest: `--color`\n├─ try; curios run --help\n└─ [error] --colour",
        ),
        (
            vec!["curios", "--budget", "9", "check", "-"],
            "unknown flag\n│  `--budget` is no flag of `curios`\n│  `curios check` takes it, after its name\n├─ try; curios check --help\n└─ [error] --budget",
        ),
        (
            vec!["curios", "--nonsense", "check", "-"],
            "unknown flag\n│  `--nonsense` is no flag of `curios`\n├─ try; curios --help\n└─ [error] --nonsense",
        ),
        (
            vec!["curios", "run", "--color", "sometimes"],
            "invalid value\n│  written: `sometimes`\n│  `--color` takes one of: `auto`, `always`, `never`\n├─ try; curios run --help\n└─ [error] --color",
        ),
        (
            vec!["curios", "run", "--budget", "10_000"],
            "invalid value\n│  written: `10_000`\n│  `--budget` takes a whole number, in digits alone\n├─ try; curios run --help\n└─ [error] --budget",
        ),
        (
            vec!["curios", "run", "--budget", "99999999999999999999"],
            "invalid value\n│  written: `99999999999999999999`\n│  `--budget` takes no number this large\n├─ try; curios run --help\n└─ [error] --budget",
        ),
        (
            vec!["curios", "run", "--port", "99999"],
            "invalid value\n│  written: `99999`\n│  `--port` takes no number this large\n├─ try; curios run --help\n└─ [error] --port",
        ),
        (
            vec!["curios", "compile", "--output"],
            "missing argument\n│  `--output` takes a value\n├─ try; curios compile --help\n└─ [error] --output",
        ),
        (
            vec!["curios", "wonder", "--at", "12:5"],
            "invalid value\n│  written: `12:5`\n│  a place is a file, a line and a column, each from one, as a report closes on one, as in `app.crs:12:5`\n├─ try; curios wonder --help\n└─ [error] --at",
        ),
        (
            vec!["curios", "wonder", "--name", "std/Bool"],
            "invalid value\n│  written: `std/Bool`\n│  a declaration is named by its absolute path, as in `/std/Bool/not`, and a witness by its name as `--witnesses` lists it\n├─ try; curios wonder --help\n└─ [error] --name",
        ),
        (
            vec!["curios", "wonder", "--witnesses"],
            "missing argument\n│  `curios wonder` takes `--name <PATH>`\n├─ try; curios wonder --help\n└─ [error] curios wonder",
        ),
        (
            vec!["curios"],
            "missing argument\n│  `curios` takes a command\n├─ try; curios --help\n└─ [error] curios",
        ),
        (
            vec!["curios", "pin"],
            "missing argument\n│  `curios pin` takes a command\n├─ try; curios pin --help\n└─ [error] curios pin",
        ),
        (
            vec!["curios", "curate", "extra"],
            "surplus argument\n│  `extra` is no argument `curios curate` takes\n├─ try; curios curate --help\n└─ [error] extra",
        ),
        (
            vec!["curios", "wonder", "--tests", "--server"],
            "conflicting flags\n│  `--tests` and `--server` cannot stand together\n├─ try; curios wonder --help\n└─ [error] --tests",
        ),
    ] {
        let words = words.into_iter().map(OsString::from).collect::<Vec<_>>();
        let error = Cli::try_parse_from(words.clone()).unwrap_err();

        assert_eq!(refused(&error, &words).render(), expected, "{words:?}");
    }

    // A command below a command is named whole, so the help it is sent to is the one that says what it takes.
    let words = ["curios", "pin", "dependency"].map(OsString::from);
    let error = Cli::try_parse_from(words.clone()).unwrap_err();
    assert!(
        refused(&error, &words)
            .render()
            .contains("├─ try; curios pin dependency --help\n└─ [error] curios pin dependency"),
    );
}
