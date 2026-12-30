//! What `curios check` does at the command line: the report on stdout, the exit code it turns on, and the one lint decided over a package rather than a unit.

use {
    crate::standard_library,
    curios::CABINET,
    curios_common::{fill, test_support::*},
    curios_package::Cabinet,
    std::{
        collections::BTreeSet,
        fs,
        io::Write,
        os::unix,
        path::{Path, PathBuf},
        process::{self, Command, Output, Stdio},
    },
};

/// A directory of its own, shared with no other test and gone with it.
fn temporary(name: &str) -> Temporary {
    Temporary::new("cli-check", name)
}

fn write(root: &Path, path: &str, contents: &str) {
    let path = root.join(path);
    fs::create_dir_all(path.parent().expect("a file written has a parent"))
        .expect("the test's directory is made");
    fs::write(path, contents).expect("the test's file is written");
}

/// An executable whose file is not where its row says is refused with what asked for the file and the key that says where it is, by `check` and by `run`. With the key written, both take it.
#[test]
fn a_declared_executable_whose_file_is_elsewhere_is_told_of_its_row() {
    let root = temporary("elsewhere");
    let manifest = |row: &str| {
        let head = concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[executables]\n"
        );
        write(&root, "curios.toml", &format!("{head}serve = {row}\n"));
    };
    write(&root, "tools/serve.crs", "/std/print(\"served\")\n");
    let commands = [&["check"][..], &["run", "serve"]];

    manifest("{}");
    for command in commands {
        let output = curios(&root, command, "");
        let said = format!(
            "{}{}",
            stdout(&output),
            String::from_utf8_lossy(&output.stderr)
        );
        assert_eq!(output.status.code(), Some(1), "{said}");
        assert!(
            said.contains("unreadable file")
                && said.contains("an executable of `app` is compiled from this file")
                && said.contains("its row in `[executables]` may state another `path`"),
            "{said}"
        );
    }

    manifest("{ path = \"tools/serve.crs\" }");
    for command in commands {
        let output = curios(&root, command, "");
        assert_eq!(output.status.code(), Some(0), "{}", stdout(&output));
    }
}

/// Run the compiler in `root`, with the arguments given and `stdin` on its standard input.
fn curios(root: &Path, arguments: &[&str], stdin: &str) -> Output {
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(root)
        .args(arguments)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("run the compiler");
    child
        .stdin
        .take()
        .expect("the command's stream is piped")
        .write_all(stdin.as_bytes())
        .expect("the program is written to the command");
    child.wait_with_output().expect("the compiler exits")
}

fn stdout(output: &Output) -> String {
    String::from_utf8_lossy(&output.stdout).into_owned()
}

/// A library header that is there and cannot be followed refuses the package for the file: a link that leads nowhere is no absence of a library, which would check the package without it and report nothing.
#[test]
fn a_library_header_that_leads_nowhere_refuses_the_package() {
    let root = temporary("dangling_header");
    write(
        &root,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    unix::fs::symlink("nowhere.crs", root.join("lib.crs")).unwrap();

    let output = curios(&root, &["check"], "");
    let said = format!(
        "{}{}",
        stdout(&output),
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(output.status.code(), Some(1), "{said}");
    assert!(said.contains("unreadable file"), "{said}");
}

/// A source or a manifest that leads to a device refuses the package for it, where a read of one would answer an empty text or never end. The control is an empty library, which is a file.
#[test]
fn a_source_or_a_manifest_that_is_no_file_refuses_the_package() {
    let checked = |name: &str, linked: Option<(&str, &str)>| {
        let root = temporary(name);
        write(
            &root,
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\n"
            ),
        );
        write(&root, "lib.crs", "");
        if let Some((place, target)) = linked {
            fs::remove_file(root.join(place)).unwrap();
            unix::fs::symlink(target, root.join(place)).unwrap();
        }

        curios(&root, &["check"], "")
    };

    for (name, place, target) in [
        ("source_null", "lib.crs", "/dev/null"),
        ("source_zero", "lib.crs", "/dev/zero"),
        ("manifest_null", "curios.toml", "/dev/null"),
    ] {
        let output = checked(name, Some((place, target)));
        let said = format!(
            "{}{}",
            stdout(&output),
            String::from_utf8_lossy(&output.stderr)
        );
        assert_eq!(output.status.code(), Some(1), "{name}: {said}");
        assert!(
            said.contains("it is neither a file nor a directory"),
            "{name}: {said}"
        );
    }

    let empty = checked("source_empty", None);
    assert!(empty.status.success(), "{empty:?}");
}

/// A derived `Cmp` with no `Ord` beside it, in the standard library's own package, is refused naming the witness it wants, as in any other unit, rather than stopping the compiler: the derivation's read of `Ord/ord` records a need while `Ord` is not yet in hand, which voids the attempt until it is. Asked of a copy, so the tree's own package keeps no cabinet.
#[test]
fn a_derived_cmp_with_no_ord_in_the_standard_library_names_the_witness_it_wants() {
    let root = temporary("std_cmp_without_ord");
    standard_library(&root);
    let ordering = root.join("Ordering.crs");
    let text = fs::read_to_string(&ordering).unwrap();
    fs::write(
        &ordering,
        fill!("${text}\npub induct Probe: pub Type | one() | two() end\n\nsatisfy Cmp(Probe) {\n    ..\n}\n", text),
    )
    .unwrap();

    let output = curios(&root, &["check"], "");
    let said = format!(
        "{}{}",
        stdout(&output),
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(output.status.code(), Some(1), "{said}");
    assert!(
        stdout(&output).contains("no witness\n│  wanted: `Ord(Probe)`\n"),
        "{said}"
    );
}

/// A file a package holds and no `mod` declares is checked on its own, with nothing said of that: a clean one exits 0 and reports nothing.
#[test]
fn a_clean_file_no_mod_declares_lints_clean_on_its_own() {
    let root = temporary("unreached");
    write(
        &root,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    write(&root, "lib.crs", "");
    write(&root, "stray.crs", "pub def word : /std/Str = \"clean\";\n");

    let checked = curios(&root, &["check", "stray.crs"], "");
    let text = stdout(&checked);
    assert_eq!(checked.status.code(), Some(0), "{text}");
    assert!(text.is_empty(), "{text}");
}

/// A lint is reported on stdout as `run` reports an error, and turns the exit into 1; a clean program exits 0 with nothing on stdout. Standard error narrates the check either way, and ends on the count.
#[test]
fn a_lint_is_reported_on_stdout_with_exit_one_and_a_clean_program_exits_zero() {
    let root = temporary("stdin");
    fs::create_dir_all(&root).unwrap();

    let checked = curios(
        &root,
        &["check", "-"],
        "use /std/{Bool}\n/std/print(\"\")\n",
    );
    assert_eq!(checked.status.code(), Some(1));
    let text = stdout(&checked);
    assert!(
        text.starts_with("unused import\n│  `Bool` is never used\n│  delete it"),
        "{text}"
    );
    assert!(text.contains("└─ [lint] <stdin>:1:11"), "{text}");
    // The program is checked under its own name, a blank line parts the narration from the report, and the count closes.
    let narrated = String::from_utf8_lossy(&checked.stderr);
    assert!(
        narrated.starts_with("Checking `<stdin>`\nChecked `<stdin>` in "),
        "{narrated}"
    );
    assert!(narrated.ends_with("s\n\n1 lint\n"), "{narrated}");

    let clean = curios(&root, &["check", "-"], "/std/print(\"\")\n");
    assert!(clean.status.success());
    assert!(clean.stdout.is_empty());
    let narrated = String::from_utf8_lossy(&clean.stderr);
    assert!(
        narrated.starts_with("Checking `<stdin>`\nChecked `<stdin>` in "),
        "{narrated}"
    );
    assert!(narrated.ends_with("s\n0 lints\n"), "{narrated}");
}

/// Several subjects are one report: each file checked under its own name in the order named, their lints together on stdout, one count over all of them closing the narration, and the exit any one of them turns. One fact reached by several subjects is one finding.
#[test]
fn several_subjects_are_checked_into_one_report() {
    let root = temporary("several");
    write(&root, "clean.crs", "/std/print(\"\")\n");
    write(&root, "first.crs", "use /std/{Bool}\n/std/print(\"\")\n");
    write(&root, "second.crs", "use /std/{Nat}\n/std/print(\"\")\n");

    let checked = curios(
        &root,
        &["check", "first.crs", "clean.crs", "second.crs"],
        "",
    );
    assert_eq!(checked.status.code(), Some(1));
    let text = stdout(&checked);
    let first = text.find("└─ [lint] first.crs:1:11").expect(&text);
    let second = text.find("└─ [lint] second.crs:1:11").expect(&text);
    assert!(first < second, "{text}");
    let narrated = String::from_utf8_lossy(&checked.stderr);
    let checked = ["first.crs", "clean.crs", "second.crs"].map(|file| {
        narrated
            .find(&format!("Checking `{file}`"))
            .unwrap_or_else(|| panic!("{narrated}"))
    });
    assert!(checked.is_sorted(), "{narrated}");
    assert!(narrated.ends_with("s\n\n2 lints\n"), "{narrated}");

    let clean = curios(&root, &["check", "clean.crs", "clean.crs"], "");
    assert!(clean.status.success(), "{}", stdout(&clean));
    assert!(clean.stdout.is_empty());

    // One fact is one finding however many subjects reach it, as a library's is reached by every executable compiled against it.
    let twice = curios(&root, &["check", "first.crs", "first.crs"], "");
    assert_eq!(
        stdout(&twice).matches("└─ [lint] first.crs:1:11").count(),
        1,
        "{}",
        stdout(&twice)
    );
    assert!(String::from_utf8_lossy(&twice.stderr).ends_with("\n1 lint\n"));
}

/// Goals alone are the incomplete state every subcommand exits 2 on; a goal beside a lint is 1, since the lint is what there is to act on.
#[test]
fn goals_alone_exit_two_and_a_lint_beside_one_exits_one() {
    let root = temporary("goals");
    fs::create_dir_all(&root).unwrap();

    let goals = curios(
        &root,
        &["check", "-"],
        "pub def m : /std/Nat = ?;\n/std/print(\"\")\n",
    );
    assert_eq!(goals.status.code(), Some(2), "{}", stdout(&goals));

    let both = curios(
        &root,
        &["check", "-"],
        "def m : /std/Nat = ?;\n/std/print(\"\")\n",
    );
    assert_eq!(both.status.code(), Some(1));
    let text = stdout(&both);
    assert!(text.starts_with("`/std/Nat` expected"), "{text}");
    assert!(
        text.contains("unused declaration\n│  `m` is never used"),
        "{text}"
    );
}

/// The lints of the term a program closes with are told by whichever command elaborates it, and held by no unit: a unit `test` filed, whose tail walked no closing term, answers `check` as one `check` filed does.
#[test]
fn a_closing_terms_lints_are_told_whichever_command_came_first() {
    for (name, commands) in [
        ("closing-check-first", &["check", "test", "check"][..]),
        ("closing-test-first", &["test", "check"][..]),
    ] {
        let root = temporary(name);
        write(
            &root,
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"p\"\n"
            ),
        );
        write(
            &root,
            "exe.crs",
            "use /std/{Test, print}\n\ntest holds => Test/assert(\"it holds\", true);\n\nlet unrun = print(\"never\\n\");\nprint(\"ran\\n\")\n",
        );

        for command in commands {
            let ran = curios(&root, &[command], "");
            if *command == "check" {
                let text = stdout(&ran);
                assert_eq!(ran.status.code(), Some(1), "{name}: {text}");
                assert!(
                    text.contains("`unrun` is an action this program never runs"),
                    "{name}: {text}"
                );
            }
        }
    }
}

/// A dependency nothing in the package reached is reported by the package-entire form alone, against the manifest, and one the library reaches is not.
#[test]
fn an_unused_dependency_is_reported_for_the_package_entire() {
    let root = temporary("dependency");
    write(
        &root,
        "shape/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"shape\"\n"
        ),
    );
    write(&root, "shape/lib.crs", "pub def sides : /std/Nat = 4;\n");
    write(
        &root,
        "json/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"json\"\n"
        ),
    );
    write(&root, "json/lib.crs", "pub def depth : /std/Nat = 1;\n");
    write(
        &root,
        "app/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[dependencies]\nshape = { path = \"../shape\" }\njson = { path = \"../json\" }\n"
        ),
    );
    write(
        &root,
        "app/lib.crs",
        "pub def count : /std/Nat = /shape/sides;\n",
    );
    write(&root, "app/exe.crs", "/std/print(\"\")\n");
    let app = root.join("app");

    let entire = curios(&app, &["check"], "");
    assert_eq!(entire.status.code(), Some(1), "{}", stdout(&entire));
    let text = stdout(&entire);
    assert!(
        text.contains("unused dependency\n│  `json` is never used\n│  delete its row"),
        "{text}"
    );
    assert!(!text.contains("`shape`"), "{text}");

    // The way out, followed: without its row the package is accepted and nothing is told.
    write(
        &root,
        "app/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[dependencies]\nshape = { path = \"../shape\" }\n"
        ),
    );
    let mended = curios(&app, &["check"], "");
    assert!(mended.status.success(), "{}", stdout(&mended));
    assert!(mended.stdout.is_empty(), "{}", stdout(&mended));

    // A file is checked as its unit and says nothing about the package's rows.
    let one = curios(&app, &["check", "lib.crs"], "");
    assert!(one.status.success(), "{}", stdout(&one));
    assert!(one.stdout.is_empty());
}

/// A dependency only an executable's closing term names is used: the term is a reference the package wrote, as a declaration's is, and the program needs the row to name its module.
#[test]
fn a_dependency_only_a_closing_term_names_is_used() {
    let root = temporary("closing");
    write(
        &root,
        "dep/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"dep\"\n"
        ),
    );
    write(&root, "dep/lib.crs", "pub def answer : /std/Nat = 42;\n");
    write(
        &root,
        "app/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[dependencies]\ndep = { path = \"../dep\" }\n"
        ),
    );
    write(
        &root,
        "app/exe.crs",
        "/std/print(/std/Show/show(/dep/answer))\n",
    );

    let checked = curios(&root.join("app"), &["check"], "");
    let text = stdout(&checked);
    assert!(checked.status.success(), "{text}");
    assert!(!text.contains("unused dependency"), "{text}");
}

/// A dependency is reached by the path a reference writes, never by the package it resolves into: `use /shape/m/{x}`, where `shape` re-exports `json`'s module, reaches `shape`, whose row the package needs, and leaves `json` unused, whose row it does not, `json` staying mounted through `shape`.
#[test]
fn a_dependency_is_reached_by_the_path_written_and_not_by_what_it_resolves_into() {
    let root = temporary("re-exported");
    write(
        &root,
        "json/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"json\"\n"
        ),
    );
    write(
        &root,
        "json/lib.crs",
        "pub mod m {\n    pub def x : /std/Nat = 1;\n}\n",
    );
    write(
        &root,
        "shape/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"shape\"\n\n[dependencies]\njson = { path = \"../json\" }\n"
        ),
    );
    write(&root, "shape/lib.crs", "pub use /json/{mod m}\n");
    write(
        &root,
        "app/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[dependencies]\nshape = { path = \"../shape\" }\njson = { path = \"../json\" }\n"
        ),
    );
    write(
        &root,
        "app/lib.crs",
        "use /shape/m/{x}\n\npub def count : /std/Nat = x;\n",
    );
    write(&root, "app/exe.crs", "/std/print(\"\")\n");
    let app = root.join("app");

    let entire = curios(&app, &["check"], "");
    let text = stdout(&entire);
    assert!(
        text.contains("unused dependency\n│  `json` is never used\n│  delete its row"),
        "{text}"
    );
    assert!(!text.contains("`shape`"), "{text}");
}

/// What a text that was not read names is not known, so no dependency of its package is told: where one item was not read, where the lowering refuses the unit, and where a program closes with no term. Mended to name nothing of the dependency, each package is told of it.
#[test]
fn a_dependency_of_a_package_that_was_not_read_whole_is_not_told() {
    let root = temporary("unread-dependency");
    write(
        &root,
        "dep/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"dep\"\n"
        ),
    );
    write(&root, "dep/lib.crs", "pub def answer : /std/Nat = 42;\n");
    write(
        &root,
        "app/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[dependencies]\ndep = { path = \"../dep\" }\n"
        ),
    );

    let told = |library: &str, program: &str, refused: &str| {
        write(&root, "app/lib.crs", library);
        write(&root, "app/exe.crs", program);
        let text = stdout(&curios(&root.join("app"), &["check"], ""));
        assert!(text.contains(refused), "{text}");

        text.contains("unused dependency\n│  `dep` is never used")
    };

    assert!(!told(
        "pub def a : /std/Nat = /dep/answer 1;\n",
        "/std/print(\"\")\n",
        "syntax error"
    ));
    assert!(!told(
        "pub def a : /std/Nat = /dep/answer;\npub def a : /std/Nat = 1;\n",
        "/std/print(\"\")\n",
        "duplicate declaration"
    ));
    assert!(!told(
        "pub def a : /std/Nat = 1;\n",
        "/std/print(/std/Show/show(/dep/answer)\n",
        "syntax error"
    ));
    assert!(told(
        "pub def a : /std/Nat = 1;\n",
        "/std/print(\"\")\n",
        "unused dependency"
    ));
}

/// A file whose `mod` line could not be read is its library's still, which reports the line: checked on its own it would be told that a dependency its package declares names nothing.
#[test]
fn a_file_whose_mod_line_was_not_read_is_checked_as_its_librarys() {
    let root = temporary("unread-line");
    write(
        &root,
        "dep/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"dep\"\n"
        ),
    );
    write(&root, "dep/lib.crs", "pub def answer : /std/Nat = 42;\n");
    write(
        &root,
        "app/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[dependencies]\ndep = { path = \"../dep\" }\n"
        ),
    );
    write(&root, "app/lib.crs", "pub mod = area\n");
    write(
        &root,
        "app/area.crs",
        "pub def a : /std/Nat = /dep/answer;\n",
    );

    let checked = curios(&root.join("app"), &["check", "area.crs"], "");
    let text = stdout(&checked);
    assert_eq!(checked.status.code(), Some(1), "{text}");
    assert!(text.contains("└─ [error] lib.crs:1:"), "{text}");
    assert_eq!(text.matches("└─").count(), 1, "{text}");
}

/// A module whose file stands where it would be read from, and which nothing declares, is told of the file and of the line that declares it: in the library that would hold it, and to a program that reads the library, where the line is `pub`. With the line written the package checks. With no such file, and where a program reaches for a file its library declares, nothing is said of one, nor of the file a library or a program begins at.
#[test]
fn a_module_file_nothing_declares_is_told_with_the_line_that_would() {
    let double = Some("pub def double(n: /std/Nat) -> /std/Nat => n + n;\n");
    let here = "`util.crs` is there, and no `mod` line in this module declares it";
    let there = "`util.crs` is there, and no `mod` line in `/app` declares it";
    let reading = "use util/{double}\npub def four: /std/Nat = double(2);\n";
    let program = "use /app/util/{double}\n/std/print(/std/Nat/to_str(double(2)))\n";
    let beside = "use util/{double}\n/std/print(/std/Nat/to_str(double(2)))\n";
    let plain = "/std/print(\"\")\n";

    for (name, util, library, executable, told) in [
        (
            "own",
            double,
            reading,
            plain,
            Some([here, "write `mod util` in this module"]),
        ),
        (
            "read",
            double,
            "",
            program,
            Some([there, "write `pub mod util` in `/app`"]),
        ),
        ("absent", None, reading, plain, None),
        ("theirs", double, "pub mod util\n", beside, None),
        (
            "root",
            None,
            "pub def double(n: /std/Nat) -> /std/Nat => n + n;\n",
            "use lib/{double}\n/std/print(/std/Nat/to_str(double(2)))\n",
            None,
        ),
    ] {
        let root = temporary(name);
        write(
            &root,
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\n"
            ),
        );
        write(&root, "lib.crs", library);
        write(&root, "exe.crs", executable);
        if let Some(util) = util {
            write(&root, "util.crs", util);
        }

        let checked = curios(&root, &["check"], "");
        let said = stdout(&checked);
        assert_eq!(checked.status.code(), Some(1), "{name}: {said}");
        match told {
            Some(told) => {
                assert!(
                    told.iter().all(|told| said.contains(told)),
                    "{name}: {said}"
                );

                write(&root, "lib.crs", &format!("pub mod util\n{library}"));
                let declared = curios(&root, &["check"], "");
                assert_eq!(
                    declared.status.code(),
                    Some(0),
                    "{name}: {}",
                    stdout(&declared)
                );
            }
            None => assert!(!said.contains("is there, and no `mod`"), "{name}: {said}"),
        }
    }
}

/// A package that checks, of a library and the one executable that reads it.
fn checking(name: &str) -> Temporary {
    let root = temporary(name);
    write(
        &root,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[executables]\napp = {}\n"
        ),
    );
    write(&root, "lib.crs", "pub def word : /std/Str = \"clean\";\n");
    write(&root, "app.crs", "/std/print(/app/word)\n");

    root
}

/// A cabinet that cannot be written costs the reuse and never the answer: `check` reports and exits as it would have, each unit's store and the program's says it was refused, and why is said once, beneath the first of them, however many subjects the package has.
#[test]
fn a_cabinet_that_cannot_be_written_is_said_once_and_changes_nothing() {
    let taken = checking("stored");
    let stored = curios(&taken, &["check"], "");
    assert_eq!(stored.status.code(), Some(0), "{}", stdout(&stored));
    let filed = String::from_utf8_lossy(&stored.stderr);
    assert!(
        filed.contains("Stored `/app` in ") && !filed.contains("refused"),
        "a cabinet that took the units says nothing of itself: {filed}"
    );
    assert!(
        filed.contains("Stored `app` in "),
        "and the program's declarations are filed as a unit's are: {filed}"
    );

    let refused = checking("unstored");
    // A file where the objects would go.
    let objects = Cabinet::of(&refused, None).objects();
    fs::create_dir_all(objects.parent().unwrap()).unwrap();
    fs::write(&objects, "").unwrap();
    let unstored = curios(&refused, &["check"], "");
    let narrated = String::from_utf8_lossy(&unstored.stderr);

    assert_eq!(unstored.status.code(), stored.status.code(), "{narrated}");
    assert_eq!(stdout(&unstored), stdout(&stored), "the report is the same");
    assert!(
        narrated.contains("Stored `app`: refused in "),
        "the program's own store among them: {narrated}"
    );
    // Each unit's own store says the cabinet took nothing, and the reason stands beneath the first alone.
    let lines = narrated.lines().collect::<Vec<_>>();
    let refused = lines
        .iter()
        .enumerate()
        .filter(|(_, line)| line.starts_with("Stored ") && line.contains(": refused in "))
        .map(|(index, _)| index)
        .collect::<Vec<_>>();
    assert!(refused.len() > 1, "a library and a program: {narrated}");
    let beneath = lines[refused[0] + 1];
    assert!(
        beneath.starts_with("  "),
        "a line beneath the store's, no step of its own: {narrated}"
    );
    let reason = beneath.trim_start();
    assert_eq!(
        narrated.matches(reason).count(),
        1,
        "once, for a library and a program asked of one cabinet: {narrated}"
    );
}

/// A compiler that cannot read the file it runs from cannot say who reached a verdict, so it chooses to store none, and says so: `skipped`, with why beneath the first alone, where a disk that turned something down is `refused` and what is stored closes with its time. Nothing is written, and the answer is the one any compiler gives.
///
/// The file is a copy of the compiler under test, opened and removed by the shell that then runs what it opened. It is never a second name of it: a name made or removed moves the stamp of the file every other test runs from.
#[cfg(target_os = "linux")]
#[test]
fn a_compiler_whose_own_file_is_gone_says_what_it_skipped_and_why() {
    let root = checking("gone");
    let compiler = Path::new(env!("CARGO_BIN_EXE_curios"));
    let named = compiler.with_file_name(format!("curios-gone-{}", process::id()));
    fs::copy(compiler, &named).expect("a copy beside the first");

    let ran = Command::new("sh")
        .env_remove(CABINET)
        .current_dir(&root)
        .args([
            "-c",
            "exec 3<\"$1\" && rm \"$1\" && exec /proc/self/fd/3 check",
            "sh",
        ])
        .arg(&named)
        .output()
        .expect("run the compiler");
    let narrated = String::from_utf8_lossy(&ran.stderr);

    assert_eq!(ran.status.code(), Some(0), "{narrated}");
    let stored = narrated
        .lines()
        .skip_while(|line| !line.starts_with("Stored "))
        .filter(|line| line.starts_with("Stored ") || line.starts_with("  "))
        .collect::<Vec<_>>();
    assert!(
        matches!(
            stored[..],
            [
                "Stored `/app` · tests: skipped",
                why,
                "Stored `/app`: skipped",
                "Stored `app`: skipped",
            ] if why.starts_with("  the compiler could not read its own file: ")
        ),
        "{narrated}"
    );
    assert!(
        !root.join(".curios").exists(),
        "and nothing was written: {narrated}"
    );
}

/// A package's library is mounted below the root, where the declarations of a program and of a loose module stand. A path written from the root that names nothing, where the same path under the unit's own mount names a declaration, is told where that declaration stands, as a name that is not in scope is; one that names nothing under the mount either is refused with no such line; and the same text as a module or a program of its own, whose declarations stand at the root, is checked.
#[test]
fn a_path_from_the_root_that_misses_its_units_mount_is_told_where_the_name_stands() {
    const MODULE: &str = "pub mod Owner {\n    pub def secret: /std/Nat = 3;\n\n    pub mod Worker {\n        use /{${named}}\n\n        pub def read: /std/Nat = Owner/secret;\n    }\n}\n";
    let root = temporary("mount");
    write(
        &root,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );

    let named = "Owner";
    let module = fill!(MODULE, named);
    write(&root, "lib.crs", &module);
    let missed = curios(&root, &["check"], "");
    assert_eq!(missed.status.code(), Some(1));
    let text = stdout(&missed);
    assert!(
        text.starts_with(
            "unknown name\n│  `/Owner` names nothing\n│  `Owner` is `/app/Owner`\n│  write it absolute, or `use /app/{Owner}`\n│\n"
        ),
        "{text}"
    );

    let program = fill!("${module}/std/print(\"\")\n", module);
    for text in [module.as_str(), program.as_str()] {
        let checked = curios(&root, &["check", "-"], text);
        assert!(checked.status.success(), "{}", stdout(&checked));
    }

    let named = "Other";
    write(&root, "lib.crs", &fill!(MODULE, named));
    let absent = stdout(&curios(&root, &["check"], ""));
    assert!(
        absent.starts_with("unknown name\n│  `/Other` names nothing\n│\n"),
        "{absent}"
    );
}

/// A package that another brings holds its name at a program's root as one the program declared does, so the refusal says by which packages it came. Of one the program declared it says no more than that it is in scope.
#[test]
fn a_collision_with_a_package_another_brings_says_by_which() {
    let root = temporary("brought-collision");
    for (name, depends) in [
        ("deep", None),
        ("dep", Some("deep")),
        ("outer", Some("dep")),
        ("near", Some("dep")),
        ("far", Some("outer")),
    ] {
        let row = depends.map_or_else(String::new, |on| {
            format!("\n[dependencies]\n{on} = {{ path = \"../{on}\" }}\n")
        });
        write(
            &root,
            &format!("{name}/curios.toml"),
            &format!(
                "compiler = \"{}\"\nname = \"{name}\"\n{row}",
                env!("CARGO_PKG_VERSION")
            ),
        );
        write(
            &root,
            &format!("{name}/lib.crs"),
            "pub def one: /std/Nat = 1;\n",
        );
    }

    for (package, module, through) in [
        ("near", "dep", ""),
        ("near", "deep", "`/dep` depends on `/deep`\n│  "),
        (
            "far",
            "deep",
            "`/outer` depends on `/dep`\n│  `/dep` depends on `/deep`\n│  ",
        ),
    ] {
        write(
            &root,
            &format!("{package}/exe.crs"),
            &format!("mod {module} {{\n    pub def two: /std/Nat = 2;\n}}\n/std/print(\"\")\n"),
        );
        let refused = curios(&root.join(package), &["check"], "");
        let report = stdout(&refused);
        assert_eq!(refused.status.code(), Some(1), "{report}");
        assert!(
            report.contains(&format!(
                "prefix collision\n│  `mod {module}` at the root collides with a prefix already in scope: `/{module}`\n│  {through}a prefix belongs to exactly one unit"
            )),
            "{report}"
        );
    }
}

/// A module checked on its own stands at the compilation root, so an item of its own that opens a namespace claims its name there against every other unit, as a program's does, and is refused where it is written. A `let` opens none, and takes the name beside the unit's.
#[test]
fn a_loose_modules_namespace_collides_with_a_mounted_prefix() {
    let root = temporary("loose-collision");
    fs::create_dir_all(&root).unwrap();

    for (item, column, text) in [
        (
            "mod std",
            9,
            "pub mod std {\n    pub def x: Type = Type;\n}\n",
        ),
        ("induct std", 12, "pub induct std: Type\n| a()\nend\n"),
        (
            "concept std",
            13,
            "pub concept std(A: Type): Type {\n    same(a: A) -> A,\n}\n",
        ),
    ] {
        let refused = curios(&root, &["check", "-"], text);
        let report = stdout(&refused);
        assert_eq!(refused.status.code(), Some(1), "{report}");
        assert!(
            report.starts_with(&format!(
                "prefix collision\n│  `{item}` at the root collides with a prefix already in scope: `/std`"
            )) && report.contains("give it another name")
                && report.contains(&format!("└─ [error] <stdin>:1:{column}")),
            "{report}"
        );
    }

    for text in [
        "pub mod other {\n    pub def x: Type = Type;\n}\n",
        "pub def std: Type = Type;\n",
    ] {
        let accepted = curios(&root, &["check", "-"], text);
        assert!(accepted.status.success(), "{}", stdout(&accepted));
    }
}

/// The root of a module checked on its own is handed to nobody, as a program's is, so a public signature there may name a private declaration; one module below it, it may not.
#[test]
fn a_loose_modules_root_may_name_a_private_declaration_in_a_public_signature() {
    const EXPOSING: &str =
        "struct Hidden: Type {\n    n: /std/Nat,\n}\n\npub def f(h: Hidden) -> Hidden =>\n    h;\n";
    let root = temporary("loose-exposure");
    fs::create_dir_all(&root).unwrap();

    let accepted = curios(&root, &["check", "-"], EXPOSING);
    assert!(accepted.status.success(), "{}", stdout(&accepted));

    let below = curios(
        &root,
        &["check", "-"],
        &format!("pub mod M {{\n{EXPOSING}}}\n"),
    );
    let text = stdout(&below);
    assert_eq!(below.status.code(), Some(1), "{text}");
    assert!(text.contains("private item exposed"), "{text}");
}

/// A loose module is read past its broken items, as a package's library is: text on standard input whose declarations end it, the last of them read whole, is checked as the module it is, and each broken item is reported under that check.
#[test]
fn a_loose_module_reports_each_broken_item() {
    let root = temporary("broken-module");
    fs::create_dir_all(&root).unwrap();

    let checked = curios(
        &root,
        &["check", "-"],
        "use /std/{Nat}\ndef a: Nat = (1 +;\npub def b: Nat = 2;\ndef c: Nat = );\npub def d: Nat = 4;\n",
    );
    assert_eq!(checked.status.code(), Some(1));
    let text = stdout(&checked);
    assert!(
        text.contains("└─ [error] <stdin>:2:18") && text.contains("└─ [error] <stdin>:4:14"),
        "{text}"
    );
    let narrated = String::from_utf8_lossy(&checked.stderr);
    assert!(
        narrated.starts_with("Checking `<stdin>` · tests\nChecked `<stdin>` · tests: refused in "),
        "{narrated}"
    );
    assert!(narrated.ends_with("0 lints, 2 errors\n"), "{narrated}");
}

/// A program whose final term a broken item took reports every broken item it read, the one that took the term and each before it. Its text was never a unit, so nothing is narrated of a check and the count closes alone.
#[test]
fn a_program_that_lost_its_final_term_is_refused_with_each_broken_item() {
    let root = temporary("broken-program");
    fs::create_dir_all(&root).unwrap();

    let checked = curios(
        &root,
        &["check", "-"],
        "use /std/{Nat}\ndef a: Nat = (1 +;\ndef b: Nat = 2;\ndef c: Nat = );\n/std/print(Nat/to_str(b))\n",
    );
    assert_eq!(checked.status.code(), Some(1));
    let text = stdout(&checked);
    assert!(
        text.contains("└─ [error] <stdin>:2:18") && text.contains("└─ [error] <stdin>:4:14"),
        "{text}"
    );
    assert_eq!(
        String::from_utf8_lossy(&checked.stderr),
        "0 lints, 2 errors\n"
    );
}

/// Every path beneath `directory`, no link followed.
fn beneath(directory: &Path) -> BTreeSet<PathBuf> {
    let mut found = BTreeSet::new();
    let mut left = vec![directory.to_path_buf()];
    while let Some(at) = left.pop() {
        for entry in fs::read_dir(at).expect("a directory that stands") {
            let entry = entry.expect("an entry that stands");
            if entry.file_type().expect("an entry's kind").is_dir() {
                left.push(entry.path());
            }
            found.insert(entry.path());
        }
    }

    found
}

/// A project that brings a link in the place of its `.curios`, or of a directory in it, is refused before anything is written or taken away, so what the link leads to stands as it was. The control holds no link.
#[test]
fn a_project_whose_products_are_a_link_leaves_what_it_leads_to() {
    let root = temporary("linked");
    for (index, (place, target)) in [
        (".curios", ".."),
        (".curios/cabinet", "../../other/.git"),
        (".curios/cabinet/objects", "../../../other/.git/objects"),
    ]
    .into_iter()
    .enumerate()
    {
        let home = root.join(index.to_string());
        write(&home, "keepsakes/letter", "mine");
        write(&home, "other/.git/objects/aa/blob", "mine");
        write(
            &home,
            "app/curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\n"
            ),
        );
        write(&home, "app/lib.crs", "pub def one : /std/Nat = 1;\n");
        let app = home.join("app");
        let link = app.join(place);
        fs::create_dir_all(link.parent().unwrap()).unwrap();
        unix::fs::symlink(target, &link).unwrap();
        let before = beneath(&home);

        let refused = curios(&app, &["check"], "");
        let said = format!(
            "{}{}",
            stdout(&refused),
            String::from_utf8_lossy(&refused.stderr)
        );
        assert_eq!(refused.status.code(), Some(1), "{place}: {said}");
        assert!(said.contains("symbolic link"), "{place}: {said}");
        assert_eq!(beneath(&home), before, "{place}");

        fs::remove_file(&link).unwrap();
        let checked = curios(&app, &["check"], "");
        assert!(checked.status.success(), "{place}: {checked:?}");
        assert!(home.join("keepsakes/letter").is_file(), "{place}");
        assert!(home.join("other/.git/objects/aa/blob").is_file(), "{place}");
    }
}

/// A text given by a path that answers one read alone, as a shell's `<(…)` gives one, is the text that is checked, run and formatted. The control is the same text in a file, and on standard input for `format`.
#[test]
fn a_text_given_once_is_the_text_that_is_read() {
    let root = temporary("given-once");
    let refused = "def x: /std/Nat = \"a\";\n";
    write(&root, "refused.crs", refused);
    for (subject, held) in [("refused.crs", ""), ("/dev/stdin", refused)] {
        let checked = curios(&root, &["check", subject], held);
        let said = stdout(&checked);
        assert_eq!(checked.status.code(), Some(1), "{subject}: {said}");
        assert!(said.contains(&format!("{subject}:1:")), "{subject}: {said}");
    }

    let program = "/std/print(\"read\")\n";
    write(&root, "program.crs", program);
    for (subject, held) in [("program.crs", ""), ("/dev/stdin", program)] {
        let ran = curios(&root, &["run", subject], held);
        assert_eq!(ran.status.code(), Some(0), "{subject}: {ran:?}");
        assert_eq!(stdout(&ran), "read", "{subject}");
    }

    let loose = "pub def   x : /std/Nat = 1;\n";
    let formatted = curios(&root, &["format", "/dev/stdin"], loose);
    assert_eq!(formatted.status.code(), Some(0), "{formatted:?}");
    assert_eq!(
        stdout(&formatted),
        stdout(&curios(&root, &["format", "-"], loose))
    );
    assert_ne!(stdout(&formatted), loose);
}

/// A package `app` whose one dependency, `dep`, holds `library`, its program still to be written.
fn over_a_dependency(name: &str, library: &str) -> Temporary {
    let root = temporary(name);
    let manifest = |name: &str, rows: &str| {
        format!(
            "compiler = \"{}\"\nname = \"{name}\"\n{rows}",
            env!("CARGO_PKG_VERSION")
        )
    };
    write(&root, "dep/curios.toml", &manifest("dep", ""));
    write(&root, "dep/lib.crs", library);
    write(
        &root,
        "app/curios.toml",
        &manifest("app", "\n[dependencies]\ndep = { path = \"../dep\" }\n"),
    );

    root
}

/// A program's own declaration at the name of a dependency is no use of it: written by its absolute path or brought in alone by a `use`, it leaves the row as unused as one named a letter away does. What stands below the path is the dependency's, and uses it.
#[test]
fn a_programs_own_name_at_a_dependencys_path_is_no_use_of_it() {
    let root = over_a_dependency("own-name", "pub def answer: /std/Nat = 42;\n");
    let told = |name: &str, taken: &str| {
        let program = fill!(
            "def ${name}(n: /std/Nat) -> /std/Nat => n;\nmod m {\n    ${taken}\n}\n/std/print(/std/Show/show(m/two))\n",
            name,
            taken
        );
        write(&root, "app/exe.crs", &program);

        stdout(&curios(&root.join("app"), &["check"], ""))
    };
    for name in ["dep", "dop"] {
        for taken in [
            format!("pub def two: /std/Nat = /{name}(2);"),
            format!("use /{{def {name}}}\n    pub def two: /std/Nat = {name}(2);"),
        ] {
            let text = told(name, &taken);
            assert!(
                text.contains("unused dependency\n│  `dep` is never used"),
                "{taken}: {text}"
            );
        }
        let text = told(
            name,
            &format!("pub def two: /std/Nat = /{name}(/dep/answer);"),
        );
        assert!(!text.contains("unused dependency"), "{text}");
    }
}

/// A program's own public name at the name of a dependency hides nothing the dependency holds under that name: a module that writes it bare is offered both.
#[test]
fn a_programs_own_name_at_a_dependencys_path_hides_none_of_its_names() {
    let root = over_a_dependency(
        "own-name-beside",
        "pub mod deep {\n    pub def dep(n: /std/Nat) -> /std/Nat => n;\n}\n",
    );
    for name in ["dep", "dop"] {
        let program = fill!(
            "pub def ${name}(n: /std/Nat) -> /std/Nat => n;\nmod m {\n    pub def two: /std/Nat = dep(2);\n}\n/std/print(/std/Show/show(m/two))\n",
            name
        );
        write(&root, "app/exe.crs", &program);
        let text = stdout(&curios(&root.join("app"), &["check"], ""));

        assert!(text.contains("`use /dep/deep/{dep}`"), "{text}");
        assert_eq!(text.contains("`use /{dep}`"), name == "dep", "{text}");
    }
}
