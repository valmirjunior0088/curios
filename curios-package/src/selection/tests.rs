//! What an argument selects: how it is spelled, the program a name or no argument means, and the unit that declares a file.

use {super::*, curios_common::test_support::*, std::fs};

/// A tree of `(relative path, contents)` pairs, in a directory of its own that goes away with the test.
fn tree(name: &str, files: &[(&str, &str)]) -> Temporary {
    let root = Temporary::new("selection", name);

    for (path, source) in files {
        let path = root.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, source).unwrap();
    }

    fs::create_dir_all(&root).unwrap();

    root
}

/// What standard input holds wherever a test spells `-`: a program.
const STDIN: &str = "/std/print(\"\")\n";

/// [`STDIN`], as standard input supplies it.
fn supplied() -> Supplied {
    Supplied {
        text: STDIN.to_string(),
        written: WrittenIn::Program,
        path: None,
    }
}

/// What `argument` selects standing in `directory` — a file argument made whole under `directory`, since placement reads a file where it is and a test cannot move the process there — with [`STDIN`] on standard input.
fn selection(argument: Option<&str>, directory: &Path) -> Result<Selection, String> {
    let sought = match Spelling::of(argument) {
        Spelling::Stdin => {
            return Selection::supplied(supplied(), &Overlay::default())
                .map_err(|report| report.render());
        }
        Spelling::Sought(Sought::File(path)) => Sought::File(directory.join(path)),
        Spelling::Sought(sought) => sought,
    };

    Selection::of(sought, None, directory, &Overlay::default(), None)
        .map_err(|report| report.render())
}

/// The program `argument` means to a command that needs one, standing in `directory`, or the refusal it earns.
fn selected(argument: Option<&str>, directory: &Path) -> Result<Program, String> {
    match selection(argument, directory)? {
        Selection::Program(program) => Ok(program),
        Selection::Entire(entire) => entire.default_program().map_err(|report| report.render()),
        Selection::Library(_) => panic!("{argument:?} selects a library"),
        Selection::Module(_) => panic!("{argument:?} selects a module"),
    }
}

/// Whether `argument`, standing in `directory`, selects a text no package declares: a loose program or a loose module.
fn loose(argument: Option<&str>, directory: &Path) -> bool {
    match selection(argument, directory) {
        Ok(Selection::Program(program)) => program.home().is_none(),
        Ok(Selection::Module(_)) => true,
        Ok(Selection::Entire(_) | Selection::Library(_)) | Err(_) => false,
    }
}

/// The entry file `argument` resolves to inside `directory`, or the refusal it earns.
fn entry(argument: Option<&str>, directory: &Path) -> Result<PathBuf, String> {
    match selected(argument, directory)?.entry() {
        Entry::Supplied(_) => panic!("standard input has no entry file"),
        Entry::File(path) => Ok(path.clone()),
    }
}

/// The prefixes `units` mount, in order.
fn prefixes(units: Vec<RootSource>) -> Vec<String> {
    units
        .iter()
        .flat_map(|source| source.mounts())
        .map(|mount| mount.prefix.join())
        .collect()
}

/// **The dispatch.** A spelling is decided by its text alone — `-`, anything path-shaped, and every other word — before anything looks at the disk.
#[test]
fn a_spelling_is_decided_by_its_text_alone() {
    assert_eq!(Spelling::of(None), Spelling::Sought(Sought::Nothing));
    assert_eq!(Spelling::of(Some("-")), Spelling::Stdin);
    for file in [
        "scratch.crs",
        "proof.crsc",
        "./serve",
        "sub/dir/x",
        "sub\\dir\\x",
    ] {
        assert_eq!(
            Spelling::of(Some(file)),
            Spelling::Sought(Sought::File(PathBuf::from(file))),
            "{file}"
        );
    }
    assert_eq!(
        Spelling::of(Some("serve")),
        Spelling::Sought(Sought::Name("serve".to_string()))
    );
}

/// A package declaring exactly one executable is what a bare `run` means.
#[test]
fn a_bare_run_means_the_sole_executable() {
    let root = tree(
        "run-sole",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[executables]\nserve = {}\n"
                ),
            ),
            ("lib.crs", ""),
            ("serve.crs", ""),
        ],
    );

    assert_eq!(entry(None, &root).unwrap(), root.join("serve.crs"));
}

/// With more than one, `default` decides — and without a `default`, a bare run refuses listing the candidates rather than picking.
#[test]
fn a_bare_run_needs_a_default_when_there_is_a_choice() {
    let files = &[("lib.crs", ""), ("serve.crs", ""), ("bench.crs", "")];

    let ambiguous = tree("run-ambiguous", &{
        let mut files = files.to_vec();
        files.push((
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\n\n[executables]\nserve = {}\nbench = {}\n"
            ),
        ));
        files
    });

    let refusal = entry(None, &ambiguous).expect_err("two executables and no default");
    assert!(refusal.contains("more than one executable"), "{refusal}");
    assert!(
        refusal.contains("`serve`") && refusal.contains("`bench`"),
        "{refusal}"
    );
    // `compile` and `wonder --stage` resolve a bare command through the same call, so the refusal names no subcommand.
    assert!(!refusal.contains("`run`"), "{refusal}");

    let decided = tree("run-default", &{
        let mut files = files.to_vec();
        files.push((
            "curios.toml",
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"app\"\ndefault = \"bench\"\n\n[executables]\nserve = {}\nbench = {}\n"
            ),
        ));
        files
    });

    assert_eq!(entry(None, &decided).unwrap(), decided.join("bench.crs"));
}

/// `run <name>` names a declared executable, and an undeclared one is refused listing what there is.
#[test]
fn a_name_selects_a_declared_executable() {
    let root = tree(
        "run-named",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[executables]\nserve = {}\nbench = { path = \"tools/bench.crs\" }\n"
                ),
            ),
            ("lib.crs", ""),
            ("serve.crs", ""),
            ("tools/bench.crs", ""),
        ],
    );

    assert_eq!(
        entry(Some("bench"), &root).unwrap(),
        root.join("tools/bench.crs")
    );

    let refusal = entry(Some("absent"), &root).expect_err("no such executable");
    assert!(
        refusal.contains("declares no executable named `absent`"),
        "{refusal}"
    );
    assert!(refusal.contains("`serve`"), "{refusal}");
}

/// **The placement.** A file is placed by what declares it, whichever command asks: an executable's entry is that executable, and a file beside it that no `mod` declares is loose.
#[test]
fn a_file_is_placed_by_what_declares_it_not_by_where_it_sits() {
    let root = tree(
        "placed-by-declaration",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[executables]\nserve = {}\n"
                ),
            ),
            ("lib.crs", ""),
            ("serve.crs", "/std/print(\"\")\n"),
            ("scratch.crs", "/std/print(\"\")\n"),
        ],
    );

    let entry = selected(Some("serve.crs"), &root).expect("the entry");
    assert_eq!(
        entry.home().expect("a declared program").executable,
        "serve"
    );

    // A file the package holds and no `mod` reaches is taken on its own, as one no package holds is.
    let scratch = selected(Some("scratch.crs"), &root).expect("a loose file");
    assert!(scratch.home().is_none());
    assert_eq!(scratch.entry(), &Entry::File(root.join("scratch.crs")));
}

/// A file no manifest governs is loose, and has nothing to be told.
#[test]
fn a_file_argument_needs_no_project() {
    let root = tree("run-standalone", &[("scratch.crs", "/std/print(\"\")\n")]);

    let program = selected(Some("scratch.crs"), &root).expect("a loose file");
    assert_eq!(program.entry(), &Entry::File(root.join("scratch.crs")));
    assert!(program.home().is_none());
}

/// A declared executable's binary lands in the governing root's `.curios/`, nested under the package that declares it.
#[test]
fn a_declared_executable_builds_beside_its_governing_root() {
    let root = tree(
        "run-output",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"json\"]\n"
                ),
            ),
            (
                "json/curios.toml",
                "name = \"json\"\n\n[executables]\nserve = {}\n",
            ),
            ("json/lib.crs", ""),
            ("json/serve.crs", ""),
        ],
    );

    let program = selected(None, &root.join("json")).expect("an enumerated member");

    // The umbrella governs, so `.curios/` is its own — but the path *within* it names the package, so it would not move if the member left.
    let home = program
        .home()
        .expect("an enumerated member is a declared executable");
    let built = home
        .built(Target::Native)
        .unwrap_or_else(|refusal| panic!("{}", refusal.render()));
    assert!(
        built.ends_with(".curios/native/json/serve"),
        "{}",
        built.display()
    );
}

/// `-` is standard input, and it answers before anything looks for a manifest — so it means the same thing in a package as outside one, which is the whole point of dispatching lexically.
#[test]
fn a_dash_is_standard_input_everywhere() {
    let root = tree(
        "run-stdin",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[executables]\nserve = {}\n"
                ),
            ),
            ("lib.crs", ""),
            ("serve.crs", ""),
        ],
    );

    for directory in [&*root, Path::new(".")] {
        let program = selected(Some("-"), directory).expect("standard input needs no project");
        assert!(
            matches!(program.entry(), Entry::Supplied(_)) && program.home().is_none(),
            "`-` should dispatch as standard input in {}",
            directory.display()
        );
    }
}

/// An anonymous program has no file to read, so its entry is what standard input held, drained where it was selected, rather than a path invented for it.
#[test]
fn standard_input_is_drained_where_it_is_selected() {
    let program = selected(Some("-"), Path::new(".")).expect("standard input");

    assert_eq!(program.entry(), &Entry::Supplied(supplied()));
}

/// A text given once is opened as the text that was selected, whatever stands at its path by then.
#[test]
fn a_text_given_once_is_opened_as_it_was_selected() {
    let root = tree("given-once", &[("given.crs", "another text (")]);
    let path = root.join("given.crs");
    let given = Supplied {
        path: Some(path.clone()),
        ..supplied()
    };

    let Ok(Selection::Program(program)) = Selection::supplied(given, &Overlay::default()) else {
        panic!("a term closes the text");
    };
    let Ok((_, _, source)) = program.opened() else {
        panic!("the text selected parses");
    };

    assert_eq!(source.text(), STDIN);
    assert_eq!(program.named(), Named::File(path));
}

/// A package of nothing but programs compiles them against its dependencies alone — there is no library of its own to put last.
#[test]
fn a_package_of_programs_alone_runs_them() {
    let root = tree(
        "run-programs-only",
        &[
            (
                "app/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[dependencies]\nbase = { path = \"../base\" }\n\n[executables]\nserve = {}\n"
                ),
            ),
            ("app/serve.crs", ""),
            (
                "base/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"base\"\n"
                ),
            ),
            ("base/lib.crs", ""),
        ],
    );

    let program = selected(None, &root.join("app")).expect("a package with no library");

    assert_eq!(program.entry(), &Entry::File(root.join("app/serve.crs")));
    assert_eq!(prefixes(program.into_units()), vec!["/base".to_string()]);
}

/// An executable compiles against its package's full scope: its own library last, everything it depends on before that.
#[test]
fn an_executable_compiles_against_its_package_and_its_dependencies() {
    let root = tree(
        "run-scope",
        &[
            (
                "app/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[dependencies]\nbase = { path = \"../base\" }\n\n[executables]\nserve = {}\n"
                ),
            ),
            ("app/lib.crs", ""),
            ("app/serve.crs", ""),
            (
                "base/curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"base\"\n"
                ),
            ),
            ("base/lib.crs", ""),
        ],
    );

    let program = selected(None, &root.join("app")).expect("a sole executable");

    assert_eq!(
        program.home().expect("a declared executable").executable,
        "serve"
    );
    assert_eq!(
        prefixes(program.into_units()),
        vec!["/base".to_string(), "/app".to_string()]
    );
}

/// The package's own executable is found rather than declared, so a refusal listing it says what declared it: a reader who wrote one row and is told the package declares two would otherwise look for the second in the manifest.
#[test]
fn a_found_executable_is_listed_with_the_file_that_declares_it() {
    let root = tree(
        "run-found-listed",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[executables]\nserve = {}\n"
                ),
            ),
            ("serve.crs", ""),
            ("exe.crs", ""),
        ],
    );

    let refusal = entry(None, &root).expect_err("two executables and no default");
    assert!(
        refusal.contains("it declares: `app`, by `exe.crs`, `serve`"),
        "{refusal}"
    );
}

/// A `default` naming the package itself is the one the parser lets through without a row, on the promise that a run says what is missing: so the refusal names `exe.crs`, the file whose presence would have declared it.
#[test]
fn a_default_naming_the_absent_own_executable_names_the_file_that_would_declare_it() {
    let root = tree(
        "run-own-absent",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\ndefault = \"app\"\n\n[executables]\nserve = {}\n"
                ),
            ),
            ("lib.crs", ""),
            ("serve.crs", ""),
        ],
    );

    let refusal = entry(None, &root).expect_err("no exe.crs to mean");
    assert!(
        refusal.starts_with("unknown executable\n│  `app` has no executable of its own\n│  no `exe.crs` sits beside the manifest\n│  no key of `[executables]` has that name\n│  it declares: `serve`\n"),
        "{refusal}"
    );

    // Asked for by name rather than through `default`, the same absence earns the same words.
    let refusal = entry(Some("app"), &root).expect_err("no exe.crs to mean");
    assert!(
        refusal.contains("`app` has no executable of its own"),
        "{refusal}"
    );
}

/// A package declaring no executable refuses a bare command naming the two ways to declare one — and no subcommand, since `compile` and `wonder --stage` reach the same refusal.
#[test]
fn a_bare_command_on_a_package_of_a_library_alone_says_how_to_declare_one() {
    let root = tree(
        "run-no-executable",
        &[
            ("lib.crs", ""),
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n"
                ),
            ),
        ],
    );

    let refusal = entry(None, &root).expect_err("no executable to mean");
    assert!(
        refusal.starts_with("no executable\n│  `app` declares no executable\n│  add `exe.crs`, or declare one in `[executables]`\n"),
        "{refusal}"
    );
}

/// No argument selects the package entire: its library, and then every program it declares, by name.
#[test]
fn no_argument_selects_the_package_entire() {
    let root = tree(
        "entire",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[executables]\nserve = {}\nbench = {}\n"
                ),
            ),
            ("lib.crs", ""),
            ("serve.crs", ""),
            ("bench.crs", ""),
        ],
    );

    let Selection::Entire(entire) =
        Selection::of(Sought::Nothing, None, &root, &Overlay::default(), None)
            .expect("a governed package")
    else {
        panic!("no argument is the package entire");
    };

    let library = entire.library().expect("a scope").expect("a library");
    assert!(library.units.scope.is_empty());
    assert_eq!(prefixes(vec![library.units.unit]), vec!["/app".to_string()]);

    let programs = entire.programs().expect("every program");
    let names = programs
        .iter()
        .map(|program| {
            program
                .home()
                .expect("a declared program")
                .executable
                .as_str()
        })
        .collect::<Vec<_>>();
    assert_eq!(names, vec!["bench", "serve"]);
}

/// A module the library's header declares is placed in the library, selected through that file.
#[test]
fn a_declared_library_module_selects_the_library_through_it() {
    let root = tree(
        "placed-library",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n"
                ),
            ),
            ("lib.crs", "pub mod util\n"),
            ("util.crs", ""),
        ],
    );

    let Selection::Library(library) = selection(Some("util.crs"), &root).expect("a placed file")
    else {
        panic!("a declared module of the library is the library");
    };

    assert_eq!(library.through, Some(root.join("util.crs")));
    assert!(library.units.scope.is_empty());
}

/// A library whose header is gone by the time the graph is walked answers no library, so the file is placed as in a package with none.
#[test]
fn a_library_whose_header_is_gone_is_selected_through_no_file() {
    let root = tree(
        "unplaced-library",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n"
                ),
            ),
            ("util.crs", ""),
        ],
    );
    let governing = Governing::of(&root, None).expect("a governed package");

    assert!(
        library_through(&governing, &Overlay::default(), &root.join("util.crs"))
            .expect("the graph is walked")
            .is_none()
    );
}

/// A file no package declares is read once, where it is selected: a program and a module alike are opened as the text that said what each is, whatever their files hold by then.
#[test]
fn a_loose_file_is_opened_as_the_text_it_was_selected_by() {
    let root = tree(
        "read-once",
        &[
            ("program.crs", STDIN),
            ("module.crs", "def held: /std/Nat = 1;\n"),
        ],
    );
    let Ok(Selection::Program(program)) = selection(Some("program.crs"), &root) else {
        panic!("a term closes the text");
    };
    let Ok(Selection::Module(module)) = selection(Some("module.crs"), &root) else {
        panic!("no term closes the text");
    };
    for name in ["program.crs", "module.crs"] {
        fs::write(root.join(name), "").unwrap();
    }

    let Ok((_, _, source)) = program.opened() else {
        panic!("the text selected parses");
    };
    assert_eq!(source.text(), STDIN);
    let Ok((entrypoint, _)) = module.opened() else {
        panic!("the text selected parses");
    };
    assert_eq!(entrypoint.module.items.len(), 1);
}

/// An executable's entry is its program, a module the entry's `mod` chain reaches is the same program selected through that module, and a file beside the entry that no `mod` reaches is loose — told the line that would declare it.
#[test]
fn a_module_an_entry_declares_selects_its_program_and_one_it_does_not_is_loose() {
    let root = tree(
        "placed-program",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[executables]\nserve = {}\n"
                ),
            ),
            ("serve.crs", "mod helper\n/std/print(\"\")\n"),
            ("helper.crs", ""),
            ("other.crs", ""),
        ],
    );

    let entry = selected(Some("serve.crs"), &root).expect("the entry");
    assert_eq!(entry.through(), None);

    let module = selected(Some("helper.crs"), &root).expect("a declared module");
    assert_eq!(module.entry(), &Entry::File(root.join("serve.crs")));
    assert_eq!(module.through(), Some(root.join("helper.crs").as_path()));

    let Ok(Selection::Module(other)) = selection(Some("other.crs"), &root) else {
        panic!("an undeclared module is a module of its own");
    };
    assert_eq!(other.entry(), &Entry::File(root.join("other.crs")));
}

/// A program whose entry cannot be read claims nothing the library declares: the library's header and a module its chain reaches are the library's, and a file no chain that was read declares is the program's, whose compilation reports the entry.
#[test]
fn an_entry_that_cannot_be_read_claims_no_file_the_library_declares() {
    let root = tree(
        "placed-unread-entry",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n"
                ),
            ),
            ("lib.crs", "pub mod util\n"),
            ("util.crs", ""),
            ("exe.crs", "use /std/{Fmt\n"),
            ("other.crs", ""),
        ],
    );

    for file in ["lib.crs", "util.crs"] {
        let Selection::Library(library) = selection(Some(file), &root).expect("a placed file")
        else {
            panic!("`{file}` is the library's");
        };
        assert_eq!(library.through, Some(root.join(file)));
    }

    let other = selected(Some("other.crs"), &root).expect("a file the broken program takes");
    assert_eq!(other.entry(), &Entry::File(root.join("exe.crs")));
    assert_eq!(other.through(), Some(root.join("other.crs").as_path()));
}

/// A header one of whose items could not be read declares what its other lines do, and a file none of them reaches is its unit's where that item may have been the line that does: the unit's compilation reports it. Where it can be no `mod` line, the file is loose, and so is one a term closes, a program being what no `mod` line declares.
#[test]
fn a_file_whose_mod_line_may_not_have_been_read_is_that_units() {
    let placed = |name: &str, library: &str, area: &str| {
        let root = tree(
            name,
            &[
                (
                    "curios.toml",
                    concat!(
                        "compiler = \"",
                        env!("CARGO_PKG_VERSION"),
                        "\"\nname = \"app\"\n"
                    ),
                ),
                ("lib.crs", library),
                ("area.crs", area),
                ("exe.crs", "/std/print(\"\")\n"),
            ],
        );
        match selection(Some("area.crs"), &root).expect("a placed file") {
            Selection::Library(library) => library.through == Some(root.join("area.crs")),
            Selection::Module(module) => {
                assert_eq!(module.entry(), &Entry::File(root.join("area.crs")));
                false
            }
            Selection::Program(program) => {
                assert_eq!(program.entry(), &Entry::File(root.join("area.crs")));
                assert!(program.home().is_none());
                false
            }
            Selection::Entire(_) => panic!("one file is asked about"),
        }
    };

    let unread = "pub mod = area\n";
    assert!(placed("placed-unread-line", unread, ""));
    assert!(placed("placed-unread-text", "pub mdo area\n", ""));
    assert!(!placed(
        "placed-read-line",
        "pub def one : /std/Nat = 1;\n",
        ""
    ));
    assert!(!placed(
        "placed-unread-let",
        "pub def : /std/Nat = 1;\n",
        ""
    ));
    assert!(!placed(
        "placed-unread-program",
        unread,
        "/std/print(\"\")\n"
    ));
}

/// A file its package's directory holds is a unit's only where a `mod` chain reaches it: below a declared module that does not declare it, in a directory no module names, spelled as no module could be, or beside a program that does not declare it, it is loose.
#[test]
fn a_file_no_mod_chain_reaches_is_loose_wherever_it_sits() {
    let root = tree(
        "unreached",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n"
                ),
            ),
            ("lib.crs", "pub mod parse\n"),
            ("parse.crs", ""),
            ("parse/lexer.crs", ""),
            ("deep/inner.crs", ""),
            ("notes.txt", ""),
            ("odd-name.crs", "/std/print(\"\")\n"),
        ],
    );
    for file in [
        "parse/lexer.crs",
        "deep/inner.crs",
        "./notes.txt",
        "odd-name.crs",
    ] {
        assert!(loose(Some(file), &root), "{file}");
    }

    // A program beside the manifest reads its modules beside itself, and one in a directory of its own reads them there.
    let programs = tree(
        "unreached-no-library",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"tool\"\n\n[executables]\nserve = { path = \"tools/serve.crs\" }\n"
                ),
            ),
            ("exe.crs", "/std/print(\"\")\n"),
            ("tools/serve.crs", "/std/print(\"\")\n"),
            ("stray.crs", ""),
            ("notes/stray.crs", ""),
        ],
    );
    for file in ["stray.crs", "notes/stray.crs"] {
        assert!(loose(Some(file), &programs), "{file}");
    }
}

/// A file no manifest above it governs is loose, with nothing to be told.
#[test]
fn a_placed_file_no_manifest_governs_is_loose() {
    let root = tree("placed-loose", &[("scratch.crs", "/std/print(\"\")\n")]);

    let Selection::Program(program) =
        selection(Some("scratch.crs"), &root).expect("an answer, not a refusal")
    else {
        panic!("a file no unit declares is a program of its own");
    };

    assert_eq!(program.entry(), &Entry::File(root.join("scratch.crs")));
    assert!(program.home().is_none() && program.declares().is_none());
}

/// An umbrella enumerating one member, with a stray file at its root and another in a directory no member holds.
fn umbrella(name: &str) -> Temporary {
    tree(
        name,
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\"]\n"
                ),
            ),
            ("app/curios.toml", "name = \"app\"\n"),
            ("app/lib.crs", "pub mod util\n"),
            ("app/util.crs", ""),
            ("scratch.crs", ""),
            ("tools/scratch.crs", ""),
        ],
    )
}

/// An umbrella declares no units, so a file whose nearest manifest is one belongs to nothing and is loose, with no package to say anything about it.
#[test]
fn a_file_no_member_holds_under_an_umbrella_is_loose() {
    let root = umbrella("umbrella-stray");

    for stray in ["scratch.crs", "tools/scratch.crs"] {
        assert!(loose(Some(stray), &root), "{stray}");
    }
}

/// A member's module is the member's library, under the umbrella's root — the nearest manifest is the member's, and the umbrella governs it.
#[test]
fn a_members_module_is_placed_in_its_library_under_the_umbrella_root() {
    let root = umbrella("umbrella-member");

    let Selection::Library(library) =
        selection(Some("app/util.crs"), &root).expect("a placed file")
    else {
        panic!("a declared module of the library is the library");
    };
    assert_eq!(library.root, root.to_path_buf());
    assert!(library.units.scope.is_empty());
}

/// Naming an umbrella outright with `--manifest` is refused: nothing can be asked of a manifest that compiles nothing.
#[test]
fn an_umbrella_named_outright_is_still_refused() {
    let root = umbrella("umbrella-named");

    let Err(refusal) = Selection::of(
        Sought::File(root.join("scratch.crs")),
        Some(&root.join("curios.toml")),
        &root,
        &Overlay::default(),
        None,
    ) else {
        panic!("an umbrella named by hand is refused");
    };
    let refusal = refusal.render();
    assert!(refusal.contains("declares an umbrella"), "{refusal}");
}

/// `--manifest` names which package places a file, so a file outside that package's directory is refused rather than placed by a manifest that cannot declare it.
#[test]
fn a_named_manifest_places_no_file_outside_its_package() {
    let root = umbrella("manifest-outside");

    let Err(refusal) = Selection::of(
        Sought::File(root.join("scratch.crs")),
        Some(&root.join("app/curios.toml")),
        &root,
        &Overlay::default(),
        None,
    ) else {
        panic!("a file outside the named package is refused");
    };
    let refusal = refusal.render();
    assert!(refusal.contains("is outside the package"), "{refusal}");
}

/// **The form.** A text no package declares is selected as what it is written as, read once, here: a module where no term closes its declarations — a unit at the compilation root, a file's and standard input's alike, Curios/Core as much as a program's text — and a program where one does, a file's text read through the overlay an editor holds before the disk. A file's stem is no part of a name, so a module is selected whatever its stem.
#[test]
fn a_loose_text_is_selected_as_what_it_is_written_as() {
    const MODULE: &str = "pub def one : /std/Nat = 1;\n";
    let root = tree(
        "loose-form",
        &[
            ("double.crs", MODULE),
            ("program.crs", STDIN),
            ("proof.crsc", ""),
            ("held.crs", STDIN),
            ("my-file.crs", MODULE),
        ],
    );
    let stdin = |text: &str| {
        Selection::supplied(
            Supplied {
                text: text.to_string(),
                written: WrittenIn::Program,
                path: None,
            },
            &Overlay::default(),
        )
    };
    let file = |name: &str, overlay: &Overlay| {
        Selection::of(Sought::File(root.join(name)), None, &root, overlay, None)
    };
    let mounted = |selection: Result<Selection, Box<Report>>| match selection {
        Ok(Selection::Module(module)) => prefixes(vec![module.unit()]),
        Ok(_) => vec!["no module".to_string()],
        Err(report) => vec![report.render()],
    };
    let none = Overlay::default();

    assert_eq!(mounted(file("double.crs", &none)), [""]);
    assert_eq!(mounted(stdin(MODULE)), [""]);
    assert_eq!(mounted(file("program.crs", &none)), ["no module"]);
    assert_eq!(mounted(stdin(STDIN)), ["no module"]);
    assert!(matches!(
        file("proof.crsc", &none),
        Ok(Selection::Module(module)) if module.entry() == &Entry::File(root.join("proof.crsc"))
    ));

    let editing = Overlay::of([(root.join("held.crs"), MODULE.to_string())]);
    assert_eq!(mounted(file("held.crs", &editing)), [""]);
    assert_eq!(mounted(file("my-file.crs", &none)), [""]);
}

/// A package that holds no library and declares no executable is refused where a command asks of it entire, naming the two files a package is made of: its sources stand in a directory nothing reads, and no lint and no failing test would read as their verdict. The control is the same package once a library is beside its manifest.
#[test]
fn a_package_that_holds_nothing_is_refused_where_it_is_asked_of_entire() {
    let root = tree(
        "entire-empty",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n"
                ),
            ),
            ("src/lib.crs", ""),
            ("src/exe.crs", STDIN),
        ],
    );
    let entire = || match selection(None, &root) {
        Ok(Selection::Entire(entire)) => entire,
        _ => panic!("no argument selects the package entire"),
    };

    let refusal = entire().parts().err().expect("it holds nothing").render();
    assert!(
        refusal.starts_with("empty package\n│  `app` holds no library and declares no executable\n│  its library would be `lib.crs`, and its executable `exe.crs`\n│  each stands beside the manifest\n"),
        "{refusal}"
    );

    fs::write(root.join("lib.crs"), "").unwrap();
    assert!(entire().parts().is_ok());
}
