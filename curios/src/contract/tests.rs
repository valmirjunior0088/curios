//! What every command admits: each way its argument can be spelled, from each place an invocation can stand, parsed as the command line spells it and admitted through the contract the command has. The table is written by hand from what the commands do, so a change to what any command accepts is a change to it.

use {
    super::*,
    crate::*,
    clap::CommandFactory,
    curios_common::{About, Report, STDIN_NAME, Style, test_support::*},
    curios_package::LooseModule,
    std::{collections::BTreeSet, fmt::Write, fs, iter, os::unix},
};

/// Where a command line spells its subject.
const SUBJECT: &str = "SUBJECT";

/// What standard input holds wherever a row of [`EXPECTED`] spells `-`: a program, as admission drains it.
fn a_program() -> Result<String, Box<Report>> {
    Ok("/std/print(\"\")\n".to_string())
}

/// What standard input holds wherever a row of [`MODULE_ON_STDIN`] spells `-`: declarations alone.
fn a_module() -> Result<String, Box<Report>> {
    Ok("pub let one : /std/Nat = 1;\n".to_string())
}

/// A refusal on one line of the table: its tag, each fact, each way out and what it is about.
fn spelled(refusal: &Report) -> String {
    let about = match &refusal.about {
        Some(About::Place(span)) => format!(" → {}", span.place(&Style::plain())),
        Some(About::Path(path)) => format!(" → {}", path.display()),
        Some(About::Named(name)) => format!(" → {name}"),
        None => String::new(),
    };
    let tries = refusal
        .tries
        .iter()
        .map(|command| format!(" · try; {command}"))
        .collect::<String>();

    format!(
        "{}: {}{tries}{about}",
        refusal.headline,
        refusal.facts.join(" · ")
    )
}

/// Every command, as the command line that invokes it.
const COMMANDS: &[&[&str]] = &[
    &["run", SUBJECT],
    &["compile", SUBJECT],
    &["compile", SUBJECT, "--output", "out"],
    &["document", SUBJECT],
    &["document", "--std", "site"],
    &["test", SUBJECT],
    &["curate"],
    &[
        "pin",
        "foreign",
        "probe",
        "--target",
        "native",
        "--path",
        "probe.wasm",
    ],
    &[
        "pin",
        "foreign",
        "probe",
        "--target",
        "browser",
        "--url",
        "https://example.invalid/probe.js",
    ],
    &["pin", "foreign", "probe", "--target", "native", "--refresh"],
    &["pin", "dependency", "json", "--path", "../json"],
    &[
        "pin",
        "dependency",
        "json",
        "--git",
        "https://example.invalid/json",
        "--rev",
        "abc",
    ],
    &["pin", "dependency", "json", "--rev", "abc"],
    &["pin", "dependency", "json", "--refresh"],
    &["new", "fresh"],
    &["check", SUBJECT],
    &["format", SUBJECT],
    &["format", "--core", SUBJECT],
    &["wonder", "--tests", SUBJECT],
    &["wonder", "--stage", "core", SUBJECT],
    &["wonder", "--stage", "anf", SUBJECT],
    &["wonder", "--at", "SUBJECT:1:1"],
    &["wonder", "--classes", SUBJECT],
    &["wonder", "--name", "/std/Bool/not", SUBJECT],
    &["wonder", "--name", "/std/Show", "--witnesses", SUBJECT],
    &["wonder", "--name", "/std/Bool/not", "--footprint", SUBJECT],
    &["wonder", "--false", SUBJECT],
    &[
        "wonder",
        "--name",
        "/std/Bool/not",
        "--stage",
        "core",
        SUBJECT,
    ],
    &[
        "wonder",
        "--name",
        "/std/Bool/not",
        "--stage",
        "anf",
        SUBJECT,
    ],
    &["wonder", "--server"],
];

/// Where an invocation stands under the tree's root, and the argument it spells there — `None` for none.
const ROWS: &[(&str, Option<&str>)] = &[
    ("work/app", None),
    ("work/app", Some("serve")),
    ("work/app", Some("absent")),
    ("work/app", Some("-")),
    ("work/app", Some("serve.crs")),
    ("work/app", Some("helper.crs")),
    ("work/app", Some("bench.crs")),
    ("work/app", Some("lib.crs")),
    ("work/app", Some("util.crs")),
    ("work/app", Some("stray.crs")),
    ("work/app", Some("proof.crsc")),
    ("work/app", Some("nested/lib.crs")),
    ("work/app", Some("<root>/scratch.crs")),
    ("work/app", Some("/dev/null")),
    ("work/app", Some("missing.crs")),
    ("work", None),
    ("work", Some("serve")),
    ("work/app/helper", None),
    ("work/app/helper", Some("bench")),
    ("work/app/nested", None),
    (".", None),
];

/// An umbrella enumerating one package, and beside the umbrella a file no manifest governs. The package declares a library with a module, two executables — the `default` one with a module its entry declares beside it, which declares one of its own in its stem directory — and holds a file nothing declares, a file of Curios/Core and a package nothing enumerates.
fn tree() -> Temporary {
    let root = Temporary::new("contract", "table");

    for (path, text) in [
        (
            "work/curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nmembers = [\"app\"]\n"
            ),
        ),
        (
            "work/app/curios.toml",
            "name = \"app\"\ndefault = \"serve\"\n\n[executables]\nserve = {}\nbench = {}\n",
        ),
        ("work/app/lib.crs", "pub mod util\n"),
        ("work/app/util.crs", ""),
        ("work/app/stray.crs", ""),
        ("work/app/proof.crsc", "/sys/Bool/True()\n"),
        ("work/app/serve.crs", "mod helper\n/std/print(\"\")\n"),
        ("work/app/helper.crs", "mod deep\n"),
        ("work/app/helper/deep.crs", ""),
        ("work/app/bench.crs", "/std/print(\"\")\n"),
        (
            "work/app/nested/curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"nested\"\n"
            ),
        ),
        ("work/app/nested/lib.crs", ""),
        ("scratch.crs", ""),
    ] {
        let path = root.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    root
}

/// `line` as the parser receives it, `SUBJECT` replaced by `argument` or dropped when there is none; standing in a word, as a place's file does, it is the file a report would spell, standard input's as `<stdin>`.
fn parsed(line: &[&str], argument: Option<&str>) -> Mode {
    let words = iter::once("curios".to_string()).chain(line.iter().filter_map(|word| {
        match (*word == SUBJECT, word.contains(SUBJECT)) {
            (true, _) => argument.map(str::to_string),
            (false, true) => Some(word.replace(
                SUBJECT,
                match argument {
                    Some("-") => STDIN_NAME,
                    written => written.unwrap_or_default(),
                },
            )),
            (false, false) => Some(word.to_string()),
        }
    }));

    Cli::try_parse_from(words)
        .unwrap_or_else(|error| panic!("{}: {error}", line.join(" ")))
        .mode
}

/// The subcommand `line` names, walked from the root for as long as its words name subcommands.
fn subcommand(line: &[&str]) -> clap::Command {
    let mut command = Cli::command();

    for word in line {
        let Some(subcommand) = command.find_subcommand(word).cloned() else {
            break;
        };
        command = subcommand;
    }

    command
}

/// The long options the command `line` names takes, pinned beside its contract, so a command that elaborates without a budget, or takes a flag it never reads, is a row written by hand.
fn options(line: &[&str]) -> String {
    let options = subcommand(line)
        .get_arguments()
        .filter(|argument| !argument.is_global_set())
        .filter_map(|argument| argument.get_long())
        .map(|long| format!("--{long}"))
        .collect::<Vec<_>>();

    match options.is_empty() {
        true => "none".to_string(),
        false => options.join(" "),
    }
}

/// Where a row stands: the tree's root, and the directory under it the invocation starts in.
struct Standing<'a> {
    root: &'a Path,
    directory: PathBuf,
}

impl Standing<'_> {
    /// `written` as the parser receives it: `<root>` spelled out, and a path from where the invocation stands made whole, since a test cannot move the process to stand there.
    fn argument(&self, written: &str) -> String {
        let written = written.replace("<root>", &self.root.display().to_string());

        match Spelling::of(Some(&written)) {
            Spelling::Sought(Sought::File(path)) => self.directory.join(path).display().to_string(),
            Spelling::Stdin | Spelling::Sought(_) => written,
        }
    }

    /// `text` with the tree's root written as `<root>`, so a row reads the same whichever directory the test was given.
    fn rooted(&self, text: &str) -> String {
        text.replace(&self.root.display().to_string(), "<root>")
    }

    /// `path` as a row writes it: from where the invocation stands when it lies under there, and from the tree's root otherwise.
    fn path(&self, path: &Path) -> String {
        match path.strip_prefix(&self.directory) {
            Ok(relative) => relative.display().to_string(),
            Err(_) => self.rooted(&path.display().to_string()),
        }
    }

    fn through(&self, file: Option<&Path>) -> String {
        file.map(|file| format!(" through {}", self.path(file)))
            .unwrap_or_default()
    }

    /// A program as a row writes it: declared by its executable's name, or loose by its entry.
    fn program(&self, program: &Program) -> String {
        match (program.home(), program.entry()) {
            (Some(home), _) => format!(
                "program {}{}",
                home.executable,
                self.through(program.through())
            ),
            (None, Entry::Supplied(supplied)) => format!("loose {}", supplied.invoked().display()),
            (None, Entry::File(path)) => format!("loose {}", self.path(path)),
        }
    }

    /// A loose module as a row writes it, by its file or `-`.
    fn module(&self, module: &LooseModule) -> String {
        match module.entry() {
            Entry::Supplied(supplied) => format!("module {}", supplied.invoked().display()),
            Entry::File(path) => format!("module {}", self.path(path)),
        }
    }

    fn library(&self, library: &Library) -> String {
        format!(
            "library {}{}",
            library.package,
            self.through(library.through.as_deref())
        )
    }

    fn rewritten(&self, rewritten: &Rewritten) -> String {
        match rewritten {
            Rewritten::Files(paths, within) => format!(
                "files {} within {}",
                paths
                    .iter()
                    .map(|path| self.path(path))
                    .collect::<Vec<_>>()
                    .join(" "),
                within.line_width.columns()
            ),
            Rewritten::Supplied(within, supplied) => {
                let read = match supplied.written {
                    WrittenIn::Program => "",
                    WrittenIn::CoreText => " as Curios/Core",
                };
                let from = match &supplied.path {
                    Some(path) => format!("the text of {}", self.path(path)),
                    None => "standard input".to_string(),
                };
                format!("{from} within {}{read}", within.line_width.columns())
            }
        }
    }

    /// What `mode` admits its argument as, standing here, with what `held` reads on standard input, or the refusal it earns.
    fn admitted(&self, mode: &Mode, held: &dyn Fn() -> Result<String, Box<Report>>) -> String {
        let contract = mode.contract();
        let subject = mode.subject();
        let directory = self.directory.as_path();
        let stdin = StandardInput {
            core: mode.core(),
            read: held,
        };

        let admitted = match contract.accepts {
            Accepts::Program => contract
                .admit_program(subject, None, directory, None, &stdin)
                .and_then(|program| {
                    // What `compile` builds goes somewhere, which admission answers beside the program.
                    if let Mode::Compile {
                        target: TargetValue(target),
                        output_path,
                        ..
                    } = mode
                    {
                        contract.output(&program, output_path.as_deref(), *target)?;
                    }

                    Ok(self.program(&program))
                }),
            Accepts::ProgramOrLibrary => contract
                .admit_staged(subject, None, directory, None, &stdin)
                .map(|staged| match staged {
                    Staged::Program(program) => self.program(&program),
                    Staged::Library(library) => self.library(&library),
                    Staged::Module(module) => self.module(&module),
                }),
            Accepts::Scope => contract
                .admit_scope(subject, None, directory, None, &stdin)
                .map(|scope| match scope {
                    Scope::Program(program) => self.program(&program),
                    Scope::Library(library) => self.library(&library),
                    Scope::Module(module) => self.module(&module),
                    Scope::Prelude => "the prelude".to_string(),
                }),
            Accepts::Library => contract
                .admit_library(subject, None, directory, None, &stdin)
                .map(|library| self.library(&library)),
            Accepts::Any => contract
                .admit_any(subject, None, directory, None, &stdin)
                .map(|selection| match selection {
                    Selection::Program(program) => self.program(&program),
                    Selection::Library(library) => self.library(&library),
                    Selection::Module(module) => self.module(&module),
                    Selection::Entire(entire) => package_entire(&entire),
                }),
            Accepts::Entire => contract
                .admit_entire(subject, None, directory, None, &stdin)
                .map(|entire| package_entire(&entire)),
            Accepts::Files => contract
                .admit_files(
                    subject,
                    None,
                    directory,
                    &FormatSettings::default(),
                    None,
                    &stdin,
                )
                .map(|rewritten| self.rewritten(&rewritten)),
            Accepts::Nothing => Ok("takes no subject".to_string()),
        };

        match admitted {
            Ok(subject) => subject,
            Err(refusal) => format!("refused: {}", self.rooted(&spelled(&refusal))),
        }
    }
}

fn package_entire(entire: &Entire) -> String {
    format!("entire {}", entire.governing.package.name)
}

/// Every command's contract and every row it admits, as [`EXPECTED`] writes them.
fn table(root: &Path) -> String {
    let mut table = String::new();

    for line in COMMANDS {
        // A place names a file, so a line whose subject stands in a word has a row only where one is written.
        let placed = line
            .iter()
            .any(|word| *word != SUBJECT && word.contains(SUBJECT));
        let contract = parsed(line, placed.then_some("lib.crs")).contract();
        let own = match contract.own_file_only {
            true => " (its own file)",
            false => "",
        };
        writeln!(
            table,
            "{} — {:?}{own}, cabinet {:?}, leaves {:?}, options {}",
            line.join(" "),
            contract.accepts,
            contract.access,
            contract.product,
            options(line)
        )
        .unwrap();

        // A command with no subject is the same from everywhere, so it is one row.
        if contract.accepts == Accepts::Nothing {
            writeln!(table, "  takes no subject").unwrap();
            continue;
        }

        let takes_subject = line.iter().any(|word| word.contains(SUBJECT));
        for &(standpoint, written) in ROWS {
            // A command taking no subject reads no argument, so only the rows spelling none are its.
            if (!takes_subject && written.is_some()) || (placed && written.is_none()) {
                continue;
            }

            let standing = Standing {
                root,
                directory: root.join(standpoint),
            };
            let argument = written.map(|written| standing.argument(written));
            let admitted = standing.admitted(&parsed(line, argument.as_deref()), &a_program);

            writeln!(
                table,
                "  {standpoint}: {} → {admitted}",
                written.unwrap_or("(none)")
            )
            .unwrap();
        }
    }

    table
}

const EXPECTED: &str = r#"run SUBJECT — Program (its own file), cabinet Write, leaves Nothing, options --target --port --budget --manifest
  work/app: (none) → program serve
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` · try; curios run -- absent → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → refused: not a program: `run` takes a program's own file · this file is a module of `serve` · try; curios run serve → <root>/work/app/helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → refused: not a program: `run` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/lib.crs
  work/app: util.crs → refused: not a program: `run` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/util.crs
  work/app: stray.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/work/app/stray.crs
  work/app: proof.crsc → refused: not read here: `run` reads no Curios/Core · a `.crsc` file is Curios/Core, which `check` checks and `format` formats · try; curios check <root>/work/app/proof.crsc → <root>/work/app/proof.crsc
  work/app: nested/lib.crs → refused: not a program: `run` takes a program · this file belongs to the library of `/nested` · name an executable or a program file → <root>/work/app/nested/lib.crs
  work/app: <root>/scratch.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/scratch.crs
  work/app: /dev/null → refused: not a program: this text is written as a module · it has no final term to compile a program from → /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → program serve
  work/app/helper: bench → program bench
  work/app/nested: (none) → refused: no executable: `nested` declares no executable · add `exe.crs`, or declare one in `[executables]` → <root>/work/app/nested/curios.toml
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
compile SUBJECT — Program (its own file), cabinet Write, leaves Executable, options --target --output --budget --manifest
  work/app: (none) → program serve
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → refused: missing output: `compile` files what it builds under the package that declares it · standard input has none · try; curios compile - --output program → <stdin>
  work/app: serve.crs → program serve
  work/app: helper.crs → refused: not a program: `compile` takes a program's own file · this file is a module of `serve` · try; curios compile serve → <root>/work/app/helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → refused: not a program: `compile` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/lib.crs
  work/app: util.crs → refused: not a program: `compile` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/util.crs
  work/app: stray.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/work/app/stray.crs
  work/app: proof.crsc → refused: not read here: `compile` reads no Curios/Core · a `.crsc` file is Curios/Core, which `check` checks and `format` formats · try; curios check <root>/work/app/proof.crsc → <root>/work/app/proof.crsc
  work/app: nested/lib.crs → refused: not a program: `compile` takes a program · this file belongs to the library of `/nested` · name an executable or a program file → <root>/work/app/nested/lib.crs
  work/app: <root>/scratch.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/scratch.crs
  work/app: /dev/null → refused: not a program: this text is written as a module · it has no final term to compile a program from → /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → program serve
  work/app/helper: bench → program bench
  work/app/nested: (none) → refused: no executable: `nested` declares no executable · add `exe.crs`, or declare one in `[executables]` → <root>/work/app/nested/curios.toml
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
compile SUBJECT --output out — Program (its own file), cabinet Write, leaves Executable, options --target --output --budget --manifest
  work/app: (none) → program serve
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → refused: not a program: `compile` takes a program's own file · this file is a module of `serve` · try; curios compile serve → <root>/work/app/helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → refused: not a program: `compile` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/lib.crs
  work/app: util.crs → refused: not a program: `compile` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/util.crs
  work/app: stray.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/work/app/stray.crs
  work/app: proof.crsc → refused: not read here: `compile` reads no Curios/Core · a `.crsc` file is Curios/Core, which `check` checks and `format` formats · try; curios check <root>/work/app/proof.crsc → <root>/work/app/proof.crsc
  work/app: nested/lib.crs → refused: not a program: `compile` takes a program · this file belongs to the library of `/nested` · name an executable or a program file → <root>/work/app/nested/lib.crs
  work/app: <root>/scratch.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/scratch.crs
  work/app: /dev/null → refused: not a program: this text is written as a module · it has no final term to compile a program from → /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → program serve
  work/app/helper: bench → program bench
  work/app/nested: (none) → refused: no executable: `nested` declares no executable · add `exe.crs`, or declare one in `[executables]` → <root>/work/app/nested/curios.toml
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
document SUBJECT — Library, cabinet Write, leaves Pages, options --std --output --budget --manifest
  work/app: (none) → library app
  work/app: serve → refused: not a library: `document` takes a library · a program is not one → <root>/work/app/serve.crs
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → refused: not a library: `document` takes a library · a program is not one → <stdin>
  work/app: serve.crs → refused: not a library: `document` takes a library · a program is not one → <root>/work/app/serve.crs
  work/app: helper.crs → refused: not a library: `document` takes a library · a program is not one → <root>/work/app/serve.crs
  work/app: bench.crs → refused: not a library: `document` takes a library · a program is not one → <root>/work/app/bench.crs
  work/app: lib.crs → library app through lib.crs
  work/app: util.crs → library app through util.crs
  work/app: stray.crs → refused: not a library: `document` takes a library · this file is a module no package declares · a `mod` line in a package's `lib.crs` puts it in that library → <root>/work/app/stray.crs
  work/app: proof.crsc → refused: not read here: `document` reads no Curios/Core · a `.crsc` file is Curios/Core, which `check` checks and `format` formats · try; curios check <root>/work/app/proof.crsc → <root>/work/app/proof.crsc
  work/app: nested/lib.crs → library nested through nested/lib.crs
  work/app: <root>/scratch.crs → refused: not a library: `document` takes a library · this file is a module no package declares · a `mod` line in a package's `lib.crs` puts it in that library → <root>/scratch.crs
  work/app: /dev/null → refused: not a library: `document` takes a library · this text is a module no package declares → /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → library app
  work/app/helper: bench → refused: not a library: `document` takes a library · a program is not one → <root>/work/app/bench.crs
  work/app/nested: (none) → library nested
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
document --std site — Nothing, cabinet None, leaves Pages, options --std --output --budget --manifest
  takes no subject
test SUBJECT — Any, cabinet Write, leaves Nothing, options --target --port --filter --budget --manifest
  work/app: (none) → entire app
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → library app through lib.crs
  work/app: util.crs → library app through util.crs
  work/app: stray.crs → module stray.crs
  work/app: proof.crsc → refused: not read here: `test` reads no Curios/Core · a `.crsc` file is Curios/Core, which `check` checks and `format` formats · try; curios check <root>/work/app/proof.crsc → <root>/work/app/proof.crsc
  work/app: nested/lib.crs → library nested through nested/lib.crs
  work/app: <root>/scratch.crs → module <root>/scratch.crs
  work/app: /dev/null → module /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → entire app
  work/app/helper: bench → program bench
  work/app/nested: (none) → entire nested
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
curate — Entire, cabinet None, leaves Sources, options --manifest
  work/app: (none) → entire app
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → entire app
  work/app/nested: (none) → entire nested
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
pin foreign probe --target native --path probe.wasm — Nothing, cabinet None, leaves Manifest, options --target --path --url --refresh --check --manifest
  takes no subject
pin foreign probe --target browser --url https://example.invalid/probe.js — Nothing, cabinet None, leaves Manifest, options --target --path --url --refresh --check --manifest
  takes no subject
pin foreign probe --target native --refresh — Nothing, cabinet None, leaves Manifest, options --target --path --url --refresh --check --manifest
  takes no subject
pin dependency json --path ../json — Nothing, cabinet None, leaves Manifest, options --path --git --rev --refresh --check --manifest
  takes no subject
pin dependency json --git https://example.invalid/json --rev abc — Nothing, cabinet None, leaves Manifest, options --path --git --rev --refresh --check --manifest
  takes no subject
pin dependency json --rev abc — Nothing, cabinet None, leaves Manifest, options --path --git --rev --refresh --check --manifest
  takes no subject
pin dependency json --refresh — Nothing, cabinet None, leaves Manifest, options --path --git --rev --refresh --check --manifest
  takes no subject
new fresh — Nothing, cabinet None, leaves Package, options none
  takes no subject
check SUBJECT — Any, cabinet Write, leaves Nothing, options --core --budget --manifest
  work/app: (none) → entire app
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → library app through lib.crs
  work/app: util.crs → library app through util.crs
  work/app: stray.crs → module stray.crs
  work/app: proof.crsc → loose proof.crsc
  work/app: nested/lib.crs → library nested through nested/lib.crs
  work/app: <root>/scratch.crs → module <root>/scratch.crs
  work/app: /dev/null → module /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → entire app
  work/app/helper: bench → program bench
  work/app/nested: (none) → entire nested
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
format SUBJECT — Files, cabinet None, leaves Rewritten, options --check --line-width --indent-width --flat-match-width --flat-match-arms --core --manifest
  work/app: (none) → files lib.crs util.crs bench.crs serve.crs helper.crs helper/deep.crs within 100
  work/app: serve → files serve.crs helper.crs helper/deep.crs within 100
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → standard input within 100
  work/app: serve.crs → files serve.crs within 100
  work/app: helper.crs → files helper.crs within 100
  work/app: bench.crs → files bench.crs within 100
  work/app: lib.crs → files lib.crs within 100
  work/app: util.crs → files util.crs within 100
  work/app: stray.crs → files stray.crs within 100
  work/app: proof.crsc → files proof.crsc within 100
  work/app: nested/lib.crs → files nested/lib.crs within 100
  work/app: <root>/scratch.crs → files <root>/scratch.crs within 100
  work/app: /dev/null → the text of /dev/null within 100
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → files <root>/work/app/lib.crs <root>/work/app/util.crs <root>/work/app/bench.crs <root>/work/app/serve.crs <root>/work/app/helper.crs deep.crs within 100
  work/app/helper: bench → files <root>/work/app/bench.crs within 100
  work/app/nested: (none) → files lib.crs within 100
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
format --core SUBJECT — Files, cabinet None, leaves Rewritten, options --check --line-width --indent-width --flat-match-width --flat-match-arms --core --manifest
  work/app: (none) → refused: surplus flag: `--core` says the text on standard input is Curios/Core · with no subject nothing reads standard input; `-` does → --core
  work/app: serve → refused: surplus flag: `--core` says the text on standard input is Curios/Core · `serve` names an executable, a program → --core
  work/app: absent → refused: surplus flag: `--core` says the text on standard input is Curios/Core · `absent` names an executable, a program → --core
  work/app: - → standard input within 100 as Curios/Core
  work/app: serve.crs → refused: surplus flag: `--core` says the text on standard input is Curios/Core · a file says what it is written in by its name: a `.crsc` is Curios/Core → --core
  work/app: helper.crs → refused: surplus flag: `--core` says the text on standard input is Curios/Core · a file says what it is written in by its name: a `.crsc` is Curios/Core → --core
  work/app: bench.crs → refused: surplus flag: `--core` says the text on standard input is Curios/Core · a file says what it is written in by its name: a `.crsc` is Curios/Core → --core
  work/app: lib.crs → refused: surplus flag: `--core` says the text on standard input is Curios/Core · a file says what it is written in by its name: a `.crsc` is Curios/Core → --core
  work/app: util.crs → refused: surplus flag: `--core` says the text on standard input is Curios/Core · a file says what it is written in by its name: a `.crsc` is Curios/Core → --core
  work/app: stray.crs → refused: surplus flag: `--core` says the text on standard input is Curios/Core · a file says what it is written in by its name: a `.crsc` is Curios/Core → --core
  work/app: proof.crsc → refused: surplus flag: `--core` says the text on standard input is Curios/Core · a file says what it is written in by its name: a `.crsc` is Curios/Core → --core
  work/app: nested/lib.crs → refused: surplus flag: `--core` says the text on standard input is Curios/Core · a file says what it is written in by its name: a `.crsc` is Curios/Core → --core
  work/app: <root>/scratch.crs → refused: surplus flag: `--core` says the text on standard input is Curios/Core · a file says what it is written in by its name: a `.crsc` is Curios/Core → --core
  work/app: /dev/null → refused: surplus flag: `--core` says the text on standard input is Curios/Core · a file says what it is written in by its name: a `.crsc` is Curios/Core → --core
  work/app: missing.crs → refused: surplus flag: `--core` says the text on standard input is Curios/Core · a file says what it is written in by its name: a `.crsc` is Curios/Core → --core
  work: (none) → refused: surplus flag: `--core` says the text on standard input is Curios/Core · with no subject nothing reads standard input; `-` does → --core
  work: serve → refused: surplus flag: `--core` says the text on standard input is Curios/Core · `serve` names an executable, a program → --core
  work/app/helper: (none) → refused: surplus flag: `--core` says the text on standard input is Curios/Core · with no subject nothing reads standard input; `-` does → --core
  work/app/helper: bench → refused: surplus flag: `--core` says the text on standard input is Curios/Core · `bench` names an executable, a program → --core
  work/app/nested: (none) → refused: surplus flag: `--core` says the text on standard input is Curios/Core · with no subject nothing reads standard input; `-` does → --core
  .: (none) → refused: surplus flag: `--core` says the text on standard input is Curios/Core · with no subject nothing reads standard input; `-` does → --core
wonder --tests SUBJECT — Any, cabinet Write, leaves Nothing, options --tests --stage --at --classes --name --false --witnesses --footprint --server --core --budget --manifest
  work/app: (none) → entire app
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → library app through lib.crs
  work/app: util.crs → library app through util.crs
  work/app: stray.crs → module stray.crs
  work/app: proof.crsc → loose proof.crsc
  work/app: nested/lib.crs → library nested through nested/lib.crs
  work/app: <root>/scratch.crs → module <root>/scratch.crs
  work/app: /dev/null → module /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → entire app
  work/app/helper: bench → program bench
  work/app/nested: (none) → entire nested
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
wonder --stage core SUBJECT — ProgramOrLibrary, cabinet Write, leaves Nothing, options --tests --stage --at --classes --name --false --witnesses --footprint --server --core --budget --manifest
  work/app: (none) → program serve
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → library app through lib.crs
  work/app: util.crs → library app through util.crs
  work/app: stray.crs → module stray.crs
  work/app: proof.crsc → loose proof.crsc
  work/app: nested/lib.crs → library nested through nested/lib.crs
  work/app: <root>/scratch.crs → module <root>/scratch.crs
  work/app: /dev/null → module /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → program serve
  work/app/helper: bench → program bench
  work/app/nested: (none) → refused: no executable: `nested` declares no executable · add `exe.crs`, or declare one in `[executables]` → <root>/work/app/nested/curios.toml
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
wonder --stage anf SUBJECT — Program, cabinet Write, leaves Nothing, options --tests --stage --at --classes --name --false --witnesses --footprint --server --core --budget --manifest
  work/app: (none) → program serve
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → refused: not a program: `wonder --stage` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/lib.crs
  work/app: util.crs → refused: not a program: `wonder --stage` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/util.crs
  work/app: stray.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/work/app/stray.crs
  work/app: proof.crsc → loose proof.crsc
  work/app: nested/lib.crs → refused: not a program: `wonder --stage` takes a program · this file belongs to the library of `/nested` · name an executable or a program file → <root>/work/app/nested/lib.crs
  work/app: <root>/scratch.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/scratch.crs
  work/app: /dev/null → refused: not a program: this text is written as a module · it has no final term to compile a program from → /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → program serve
  work/app/helper: bench → program bench
  work/app/nested: (none) → refused: no executable: `nested` declares no executable · add `exe.crs`, or declare one in `[executables]` → <root>/work/app/nested/curios.toml
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
wonder --at SUBJECT:1:1 — ProgramOrLibrary, cabinet Write, leaves Nothing, options --tests --stage --at --classes --name --false --witnesses --footprint --server --core --budget --manifest
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → library app through lib.crs
  work/app: util.crs → library app through util.crs
  work/app: stray.crs → module stray.crs
  work/app: proof.crsc → refused: not read here: `wonder --at` reads no Curios/Core · a `.crsc` file is Curios/Core, which `check` checks and `format` formats · try; curios check <root>/work/app/proof.crsc → <root>/work/app/proof.crsc
  work/app: nested/lib.crs → library nested through nested/lib.crs
  work/app: <root>/scratch.crs → module <root>/scratch.crs
  work/app: /dev/null → module /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: bench → program bench
wonder --classes SUBJECT — ProgramOrLibrary, cabinet Write, leaves Nothing, options --tests --stage --at --classes --name --false --witnesses --footprint --server --core --budget --manifest
  work/app: (none) → program serve
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → library app through lib.crs
  work/app: util.crs → library app through util.crs
  work/app: stray.crs → module stray.crs
  work/app: proof.crsc → refused: not read here: `wonder --classes` reads no Curios/Core · a `.crsc` file is Curios/Core, which `check` checks and `format` formats · try; curios check <root>/work/app/proof.crsc → <root>/work/app/proof.crsc
  work/app: nested/lib.crs → library nested through nested/lib.crs
  work/app: <root>/scratch.crs → module <root>/scratch.crs
  work/app: /dev/null → module /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → program serve
  work/app/helper: bench → program bench
  work/app/nested: (none) → refused: no executable: `nested` declares no executable · add `exe.crs`, or declare one in `[executables]` → <root>/work/app/nested/curios.toml
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
wonder --name /std/Bool/not SUBJECT — Scope, cabinet Write, leaves Nothing, options --tests --stage --at --classes --name --false --witnesses --footprint --server --core --budget --manifest
  work/app: (none) → program serve
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → library app through lib.crs
  work/app: util.crs → library app through util.crs
  work/app: stray.crs → module stray.crs
  work/app: proof.crsc → loose proof.crsc
  work/app: nested/lib.crs → library nested through nested/lib.crs
  work/app: <root>/scratch.crs → module <root>/scratch.crs
  work/app: /dev/null → module /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → program serve
  work/app/helper: bench → program bench
  work/app/nested: (none) → library nested
  .: (none) → the prelude
wonder --name /std/Show --witnesses SUBJECT — Scope, cabinet Write, leaves Nothing, options --tests --stage --at --classes --name --false --witnesses --footprint --server --core --budget --manifest
  work/app: (none) → program serve
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → library app through lib.crs
  work/app: util.crs → library app through util.crs
  work/app: stray.crs → module stray.crs
  work/app: proof.crsc → loose proof.crsc
  work/app: nested/lib.crs → library nested through nested/lib.crs
  work/app: <root>/scratch.crs → module <root>/scratch.crs
  work/app: /dev/null → module /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → program serve
  work/app/helper: bench → program bench
  work/app/nested: (none) → library nested
  .: (none) → the prelude
wonder --name /std/Bool/not --footprint SUBJECT — Program, cabinet Write, leaves Nothing, options --tests --stage --at --classes --name --false --witnesses --footprint --server --core --budget --manifest
  work/app: (none) → program serve
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → refused: not a program: `wonder --name --footprint` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/lib.crs
  work/app: util.crs → refused: not a program: `wonder --name --footprint` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/util.crs
  work/app: stray.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/work/app/stray.crs
  work/app: proof.crsc → loose proof.crsc
  work/app: nested/lib.crs → refused: not a program: `wonder --name --footprint` takes a program · this file belongs to the library of `/nested` · name an executable or a program file → <root>/work/app/nested/lib.crs
  work/app: <root>/scratch.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/scratch.crs
  work/app: /dev/null → refused: not a program: this text is written as a module · it has no final term to compile a program from → /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → program serve
  work/app/helper: bench → program bench
  work/app/nested: (none) → refused: no executable: `nested` declares no executable · add `exe.crs`, or declare one in `[executables]` → <root>/work/app/nested/curios.toml
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
wonder --false SUBJECT — Program, cabinet Write, leaves Nothing, options --tests --stage --at --classes --name --false --witnesses --footprint --server --core --budget --manifest
  work/app: (none) → program serve
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → refused: not a program: `wonder --false` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/lib.crs
  work/app: util.crs → refused: not a program: `wonder --false` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/util.crs
  work/app: stray.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/work/app/stray.crs
  work/app: proof.crsc → loose proof.crsc
  work/app: nested/lib.crs → refused: not a program: `wonder --false` takes a program · this file belongs to the library of `/nested` · name an executable or a program file → <root>/work/app/nested/lib.crs
  work/app: <root>/scratch.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/scratch.crs
  work/app: /dev/null → refused: not a program: this text is written as a module · it has no final term to compile a program from → /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → program serve
  work/app/helper: bench → program bench
  work/app/nested: (none) → refused: no executable: `nested` declares no executable · add `exe.crs`, or declare one in `[executables]` → <root>/work/app/nested/curios.toml
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
wonder --name /std/Bool/not --stage core SUBJECT — Scope, cabinet Write, leaves Nothing, options --tests --stage --at --classes --name --false --witnesses --footprint --server --core --budget --manifest
  work/app: (none) → program serve
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → library app through lib.crs
  work/app: util.crs → library app through util.crs
  work/app: stray.crs → module stray.crs
  work/app: proof.crsc → loose proof.crsc
  work/app: nested/lib.crs → library nested through nested/lib.crs
  work/app: <root>/scratch.crs → module <root>/scratch.crs
  work/app: /dev/null → module /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → program serve
  work/app/helper: bench → program bench
  work/app/nested: (none) → library nested
  .: (none) → the prelude
wonder --name /std/Bool/not --stage anf SUBJECT — Program, cabinet Write, leaves Nothing, options --tests --stage --at --classes --name --false --witnesses --footprint --server --core --budget --manifest
  work/app: (none) → program serve
  work/app: serve → program serve
  work/app: absent → refused: unknown executable: `app` declares no executable named `absent` · it declares: `bench`, `serve` → <root>/work/app/curios.toml
  work/app: - → loose -
  work/app: serve.crs → program serve
  work/app: helper.crs → program serve through helper.crs
  work/app: bench.crs → program bench
  work/app: lib.crs → refused: not a program: `wonder --name --stage` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/lib.crs
  work/app: util.crs → refused: not a program: `wonder --name --stage` takes a program · this file belongs to the library of `/app` · name an executable or a program file → <root>/work/app/util.crs
  work/app: stray.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/work/app/stray.crs
  work/app: proof.crsc → loose proof.crsc
  work/app: nested/lib.crs → refused: not a program: `wonder --name --stage` takes a program · this file belongs to the library of `/nested` · name an executable or a program file → <root>/work/app/nested/lib.crs
  work/app: <root>/scratch.crs → refused: not a program: this file is written as a module · it has no final term to compile a program from → <root>/scratch.crs
  work/app: /dev/null → refused: not a program: this text is written as a module · it has no final term to compile a program from → /dev/null
  work/app: missing.crs → refused: unreadable file: no such file or directory → <root>/work/app/missing.crs
  work: (none) → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work: serve → refused: not a package: this manifest declares an umbrella · an umbrella compiles nothing of its own · work in one of its members → <root>/work/curios.toml
  work/app/helper: (none) → program serve
  work/app/helper: bench → program bench
  work/app/nested: (none) → refused: no executable: `nested` declares no executable · add `exe.crs`, or declare one in `[executables]` → <root>/work/app/nested/curios.toml
  .: (none) → refused: no manifest: no `curios.toml` in this directory or any directory above it · run a `.crs` file by name, or work inside a package → <root>
wonder --server — Nothing, cabinet Write, leaves Nothing, options --tests --stage --at --classes --name --false --witnesses --footprint --server --core --budget --manifest
  takes no subject
"#;

/// **The table.** Every command, admitted from every row it reads.
#[test]
fn every_command_admits_what_the_table_says() {
    let root = tree();
    let table = table(&root);

    assert!(table == EXPECTED, "the table now reads:\n{table}");
}

/// **The table of a module on standard input.** Every command whose argument is its subject, admitting `-` while standard input holds declarations alone: a unit of its own wherever a library's file is one, and refused by every command that needs a program or a library.
#[test]
fn every_command_admits_a_module_on_standard_input_as_what_it_is() {
    let root = tree();
    let standing = Standing {
        root: &root,
        directory: root.join("work/app"),
    };
    let mut table = String::new();

    for line in COMMANDS {
        if !line.contains(&SUBJECT) {
            continue;
        }
        let admitted = standing.admitted(&parsed(line, Some("-")), &a_module);
        writeln!(table, "{}: {admitted}", line.join(" ")).unwrap();
    }

    assert!(table == MODULE_ON_STDIN, "the table now reads:\n{table}");
}

const MODULE_ON_STDIN: &str = r#"run SUBJECT: refused: not a program: this text is written as a module · it has no final term to compile a program from → <stdin>
compile SUBJECT: refused: not a program: this text is written as a module · it has no final term to compile a program from → <stdin>
compile SUBJECT --output out: refused: not a program: this text is written as a module · it has no final term to compile a program from → <stdin>
document SUBJECT: refused: not a library: `document` takes a library · this text is a module no package declares → <stdin>
test SUBJECT: module -
check SUBJECT: module -
format SUBJECT: standard input within 100
format --core SUBJECT: standard input within 100 as Curios/Core
wonder --tests SUBJECT: module -
wonder --stage core SUBJECT: module -
wonder --stage anf SUBJECT: refused: not a program: this text is written as a module · it has no final term to compile a program from → <stdin>
wonder --classes SUBJECT: module -
wonder --name /std/Bool/not SUBJECT: module -
wonder --name /std/Show --witnesses SUBJECT: module -
wonder --name /std/Bool/not --footprint SUBJECT: refused: not a program: this text is written as a module · it has no final term to compile a program from → <stdin>
wonder --false SUBJECT: refused: not a program: this text is written as a module · it has no final term to compile a program from → <stdin>
wonder --name /std/Bool/not --stage core SUBJECT: module -
wonder --name /std/Bool/not --stage anf SUBJECT: refused: not a program: this text is written as a module · it has no final term to compile a program from → <stdin>
"#;

/// A path no file stands at gives a text no manifest governs, so `--manifest` is refused beside one, as it is beside `-`. The control names no manifest.
#[test]
fn a_manifest_is_refused_beside_a_path_that_is_no_file() {
    let given = |manifest| given_once(Path::new("/dev/null"), manifest);

    assert!(matches!(given(None), Ok(Some(_))));
    assert_eq!(
        spelled(&given(Some(Path::new("curios.toml"))).expect_err("refused")),
        "surplus flag: `/dev/null` is no file, which no manifest governs · drop `--manifest curios.toml` → --manifest"
    );
}

/// `--core` speaks of standard input alone: beside a file, an executable's name or no subject it is refused, and beside `-` it says the text is Curios/Core.
#[test]
fn core_says_what_standard_input_alone_is_written_in() {
    assert_eq!(
        Contract::stdin_written_in(true, Some("-")).ok(),
        Some(WrittenIn::CoreText)
    );
    assert_eq!(
        Contract::stdin_written_in(false, Some("-")).ok(),
        Some(WrittenIn::Program)
    );
    for subject in [Some("proof.crsc"), Some("main.crs"), Some("serve"), None] {
        let refused = Contract::stdin_written_in(true, subject).expect_err("refused");
        assert!(
            spelled(&refused).starts_with("surplus flag: `--core` says"),
            "{}",
            spelled(&refused)
        );
    }
}

/// A flag a command reads follows the command. Written before it, it is no flag of the command line's, and is refused as any argument nothing reads is.
#[test]
fn a_flag_written_before_its_command_is_an_argument_nothing_reads() {
    let parsed =
        |words: &[&str]| Cli::try_parse_from(iter::once("curios").chain(words.iter().copied()));

    assert!(parsed(&["check", "--manifest", "curios.toml"]).is_ok());
    assert!(parsed(&["run", "--budget", "5", "serve"]).is_ok());
    for words in [
        &["--manifest", "curios.toml", "check"][..],
        &["--budget", "5", "run", "serve"],
        &["--budget", "5", "new", "fresh"],
    ] {
        let refused = parsed(words).expect_err("a flag ahead of its command is no flag");
        assert_eq!(
            refused.kind(),
            clap::error::ErrorKind::UnknownArgument,
            "{}",
            words.join(" ")
        );
    }
}

/// What the grammar holds no place for is refused where the line is parsed, by clap and before any command runs: the server takes no subject, and `wonder` one query.
#[test]
fn a_subject_for_the_server_and_a_second_query_do_not_parse() {
    let parsed =
        |words: &[&str]| Cli::try_parse_from(iter::once("curios").chain(words.iter().copied()));

    for (words, kind) in [
        (
            &["wonder", "--server", "app"][..],
            clap::error::ErrorKind::ArgumentConflict,
        ),
        (
            &["wonder", "--tests", "--stage", "core"],
            clap::error::ErrorKind::ArgumentConflict,
        ),
        (
            &["wonder", "--at", "app.crs:1:1", "app.crs"],
            clap::error::ErrorKind::ArgumentConflict,
        ),
    ] {
        let refused = parsed(words).expect_err("no such line parses");
        assert_eq!(refused.kind(), kind, "{}", words.join(" "));
    }
}

/// A view stands beside `--name` alone, one at most: beside any other query, or beside a second view, the line does not parse, where clap would otherwise waive the view's requirement of `--name` for the query that conflicts with it, and drop the view.
#[test]
fn a_view_beside_another_query_or_another_view_does_not_parse() {
    let parsed =
        |words: &[&str]| Cli::try_parse_from(iter::once("curios").chain(words.iter().copied()));

    for view in ["--witnesses", "--footprint"] {
        for query in [
            &["--tests"][..],
            &["--stage", "core"],
            &["--at", "app.crs:1:1"],
            &["--server"],
        ] {
            let words = [&["wonder"][..], query, &[view]].concat();
            let refused = parsed(&words).expect_err("a view beside another query does not parse");
            assert_eq!(
                refused.kind(),
                clap::error::ErrorKind::ArgumentConflict,
                "{}",
                words.join(" ")
            );
        }
    }

    for words in [
        &["wonder", "--name", "/std/Map", "--footprint", "--witnesses"][..],
        &[
            "wonder",
            "--name",
            "/std/Map",
            "--stage",
            "core",
            "--witnesses",
        ],
    ] {
        let refused = parsed(words).expect_err("a second view does not parse");
        assert_eq!(refused.kind(), clap::error::ErrorKind::ArgumentConflict);
    }
}

/// Every command the parser knows has a line in the table, so a command added without one fails here rather than going unexamined.
#[test]
fn every_command_the_parser_knows_is_in_the_table() {
    fn leaves(command: &clap::Command, path: &[&str], known: &mut BTreeSet<String>) {
        let subcommands = command
            .get_subcommands()
            .filter(|subcommand| subcommand.get_name() != "help")
            .collect::<Vec<_>>();

        if subcommands.is_empty() {
            known.insert(path.join(" "));
        }

        for subcommand in subcommands {
            let path = [path, &[subcommand.get_name()]].concat();
            leaves(subcommand, &path, known);
        }
    }

    let mut known = BTreeSet::new();
    leaves(&Cli::command(), &[], &mut known);

    let listed = COMMANDS
        .iter()
        .map(|line| {
            let mut command = Cli::command();
            let mut path = Vec::new();
            for word in *line {
                let Some(subcommand) = command.find_subcommand(word).cloned() else {
                    break;
                };
                path.push(*word);
                command = subcommand;
            }
            path.join(" ")
        })
        .collect::<BTreeSet<_>>();

    assert_eq!(listed, known);
}

/// Standard input is answered before any manifest is looked for, so naming one beside it is refused rather than ignored, and before standard input is drained.
#[test]
fn standard_input_is_governed_by_no_manifest() {
    let root = Temporary::new("contract", "stdin-manifest");
    fs::create_dir_all(&root).expect("the package's directory is made");
    fs::write(
        root.join("curios.toml"),
        format!(
            "compiler = \"{}\"\nname = \"app\"\n",
            env!("CARGO_PKG_VERSION")
        ),
    )
    .expect("the manifest is written");
    let stdin = StandardInput {
        core: false,
        read: &|| panic!("standard input is refused before it is drained"),
    };

    let Err(refusal) = RUN.admit_program(
        Some("-"),
        Some(&root.join("curios.toml")),
        &root,
        None,
        &stdin,
    ) else {
        panic!("a manifest cannot govern standard input");
    };
    let refusal = refusal.render();
    assert!(refusal.contains("no manifest governs"), "{refusal}");
}

/// Where a package files what it builds is asked for links again as it is written, since a checkout may put one there while the command compiles; a path the command line names is the user's, links and all.
#[test]
fn a_products_place_is_asked_for_links_again_as_it_is_written() {
    let root = Temporary::new("contract", "standing");
    let path = root.join(".curios/native/app/app");
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::create_dir_all(root.join("elsewhere")).unwrap();
    let filed = Output::Filed {
        root: root.to_path_buf(),
        path: path.clone(),
    };
    assert!(filed.standing().is_ok());

    fs::remove_dir(root.join(".curios/native/app")).unwrap();
    unix::fs::symlink("../../elsewhere", root.join(".curios/native/app")).unwrap();

    let refusal = filed.standing().expect_err("a link in the way").render();
    assert!(refusal.starts_with("symbolic link\n"), "{refusal}");
    assert!(Output::Named(path).standing().is_ok());
}
