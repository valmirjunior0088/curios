//! A package, compiled and run the way the CLI does it.
//!
//! Everything below `Selection::of` is already covered where it lives — the manifest's refusals in `curios-package`, the layout rule in `curios-surface`, the fold in `curios-pipeline`. What no other test reaches is the whole chain at once: a manifest on disk deciding what to compile, a governance walk deciding what governs it, a dependency graph deciding the order, and a program that actually runs at the end of it. A wiring mistake anywhere in that chain passes every unit test and fails here.

use {
    crate::{test_support::*, *},
    curios_common::{Qualifier, digest, test_support::*},
    curios_native::{ForeignBindings, test_support::*},
    curios_package::{Cabinet, Entry, Selection, Sought, Spelling},
    curios_pipeline::{Cache, Fold, Judging, Progress},
    curios_surface::{Overlay, RootSource, open_entrypoint},
    curios_verdict::Verdicts,
    std::{
        fs,
        os::unix,
        path::{Path, PathBuf},
    },
};

/// The entry file and the units `subject` resolves to as `run` resolves it, standing in `directory`.
fn resolved(directory: &Path, subject: Option<&str>) -> (PathBuf, Vec<RootSource>) {
    let Spelling::Sought(sought) = Spelling::of(subject) else {
        unreachable!("these fixtures name a subject on disk");
    };
    let program = match Selection::of(sought, None, directory, &Overlay::default(), None)
        .expect("a governed package")
    {
        Selection::Program(program) => program,
        Selection::Entire(entire) => entire.default_program().expect("a governed package"),
        Selection::Library(_) | Selection::Module(_) => {
            panic!("these fixtures name their executables, never a library or a module")
        }
    };
    let Entry::File(entry) = program.entry().clone() else {
        panic!("these fixtures name a subject on disk");
    };

    (entry, program.into_units())
}

/// A tree of `(relative path, contents)` pairs, in a directory of its own that goes away with the test.
fn tree(name: &str, files: &[(&str, &str)]) -> Temporary {
    let root = Temporary::new("packages", name);

    for (path, contents) in files {
        let path = root.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, contents).unwrap();
    }

    fs::create_dir_all(&root).unwrap();

    root
}

/// What `curios run` prints, standing in `directory` and asking for `subject`.
///
/// The same three steps `main` takes: resolve what was asked for, compile it against what its manifest declares, run it.
fn run(directory: &Path, subject: Option<&str>) -> Vec<u8> {
    cached(directory, subject, None)
}

/// The same, consulting `cache` — which is what the command line does inside a project.
fn cached(directory: &Path, subject: Option<&str>, cache: Option<&dyn Cache>) -> Vec<u8> {
    let (entry, units) = resolved(directory, subject);

    let (entrypoint, loader, _source) = open_entrypoint(&entry, None).expect("the entry parses");
    let (module, foreigns) = Fold::new(&Judging::default(), &units, cache)
        .compile(&entrypoint, &loader, &mut |_| {}, &mut |_| {})
        .expect("the package compiles");

    let (system, io) = MockHost::builder().build();
    run_wasm(&module, foreigns, system, ForeignBindings::empty()).expect("the program runs");

    io.output().to_vec()
}

/// What the fold did to each unit `subject` resolves to, standing in `directory`, through `cache`: read off its progress, one line a unit, in fold order.
fn folded(directory: &Path, subject: Option<&str>, cache: &dyn Cache) -> Vec<String> {
    let (entry, units) = resolved(directory, subject);

    let (entrypoint, loader, _source) = open_entrypoint(&entry, None).expect("the entry parses");
    let mut events = Vec::new();
    Fold::new(&Judging::default(), &units, Some(cache))
        .compile(
            &entrypoint,
            &loader,
            &mut |_| {},
            &mut |progress| match progress {
                Progress::Compiling { unit: prefix, .. } => {
                    events.push(format!("compiling {}", prefix.join()))
                }
                Progress::Recompiling { unit: prefix, .. } => {
                    events.push(format!("recompiling {}", prefix.join()));
                }
                Progress::Reused(prefix) => events.push(format!("reused {}", prefix.join())),
                _ => {}
            },
        )
        .expect("the package compiles");

    events
}

/// A bare `run` means the sole executable, and that executable reaches its own package's library.
///
/// The library is mounted at the package's declared name, so `greeting` is reached as `/hello/greeting` — the manifest, not the directory, is what names that prefix.
#[test]
fn a_package_runs_its_sole_executable() {
    let root = tree(
        "e2e-solo",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"hello\"\n\n[executables]\nhello = {}\n"
                ),
            ),
            (
                "lib.crs",
                "pub def greeting : /std/Str = \"from the library\";\n",
            ),
            ("hello.crs", "/std/print(/hello/greeting)\n"),
        ],
    );

    assert_eq!(run(&root, None), b"from the library");
    // Naming it explicitly is the same program: the two forms differ in dispatch, not in what they resolve to.
    assert_eq!(run(&root, Some("hello")), b"from the library");
}

/// The layout rule, through a real compilation: `mod` in the library header reads a sibling of the manifest, and that module's own children stem-nest below it.
#[test]
fn a_librarys_modules_read_from_the_manifests_directory() {
    let root = tree(
        "e2e-layout",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"app\"\n\n[executables]\napp = {}\n"
                ),
            ),
            ("lib.crs", "pub mod parse\n"),
            ("parse.crs", "pub mod lexer\n"),
            (
                "parse/lexer.crs",
                "pub def token : /std/Str = \"nested\";\n",
            ),
            ("app.crs", "/std/print(/app/parse/lexer/token)\n"),
        ],
    );

    assert_eq!(run(&root, None), b"nested");
}

/// One member reaching another through the umbrella that enumerates them both.
///
/// The whole graph in one program: the walk finds the umbrella above `app`, the `member` marker resolves `base` against its `members` list, the fold puts `base` first, and `app`'s library reaches into it.
#[test]
fn a_member_reaches_another_member_through_its_umbrella() {
    let root = tree(
        "e2e-umbrella",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\", \"base\"]\n"
                ),
            ),
            ("base/curios.toml", "name = \"base\"\n"),
            ("base/lib.crs", "pub def answer : /std/Nat = 42;\n"),
            (
                "app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nbase = { member = true }\n\n[executables]\napp = {}\n",
            ),
            (
                "app/lib.crs",
                "pub def doubled : /std/Nat = /std/Nat/add(/base/answer, /base/answer);\n",
            ),
            ("app/app.crs", "/std/print(/std/Nat/to_str(/app/doubled))\n"),
        ],
    );

    assert_eq!(run(&root.join("app"), None), b"84");
}

/// A package of nothing but programs compiles them against its dependencies alone — no vestigial library, and nothing mounted for it.
#[test]
fn a_package_with_no_library_still_runs_its_program() {
    let root = tree(
        "e2e-programs-only",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"tool\", \"base\"]\n"
                ),
            ),
            ("base/curios.toml", "name = \"base\"\n"),
            ("base/lib.crs", "pub def word : /std/Str = \"tool\";\n"),
            (
                "tool/curios.toml",
                "name = \"tool\"\n\n[dependencies]\nbase = { member = true }\n\n[executables]\ntool = {}\n",
            ),
            ("tool/tool.crs", "/std/print(/base/word)\n"),
        ],
    );

    assert_eq!(run(&root.join("tool"), None), b"tool");
}

/// A file no unit declares is loose: standing inside a package, a `.crs` path the library's `mod` lines do not reach compiles on its own, with the package's library *not* in scope.
#[test]
fn a_file_no_unit_declares_compiles_loose_inside_a_package() {
    let root = tree(
        "e2e-file",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nname = \"hello\"\n\n[executables]\nhello = {}\n"
                ),
            ),
            ("lib.crs", "pub def greeting : /std/Str = \"library\";\n"),
            ("hello.crs", "/std/print(/hello/greeting)\n"),
            ("scratch.crs", "/std/print(\"standalone\")\n"),
        ],
    );

    let scratch = root.join("scratch.crs");
    assert_eq!(
        run(&root, Some(scratch.to_str().unwrap())),
        b"standalone",
        "a file argument brings no project with it"
    );

    // And the proof that it brought none: the same file naming the library does not compile.
    let orphan = root.join("orphan.crs");
    fs::write(&orphan, "/std/print(/hello/greeting)\n").unwrap();
    let (entry, units) = resolved(&root, Some(orphan.to_str().unwrap()));
    assert!(units.is_empty(), "a file argument mounts nothing");

    let (entrypoint, loader, _source) = open_entrypoint(&entry, None).expect("the entry parses");
    let refusal = Fold::new(&Judging::default(), &units, None)
        .compile(&entrypoint, &loader, &mut |_| {}, &mut |_| {})
        .map(drop)
        .expect_err("the package's library is not in a bare file's scope")
        .to_string();
    assert!(refusal.contains("`/hello` names no module"), "{refusal}");
}

/// What a dependency shows is reached through it, whichever unit declares it: a package that depends on `mid` alone writes a path through the family `mid` re-exports of its own dependency, in a `use` it keeps and in one it exports, by a selector and by a glob. A unit it did not declare is refused by its own path, and where a `use` selects the unit itself, at the top level and in a module.
#[test]
fn a_dependencys_facade_is_walked_through_and_its_dependency_is_not_named() {
    let compiler = format!("compiler = \"{}\"\n", env!("CARGO_PKG_VERSION"));
    let row = |name: &str| format!("{name} = {{ path = \"{name}\" }}\n");

    for (library, reached) in [
        (
            "use /mid/Shape/{dot}\npub def shown: /mid/Shape = dot();",
            true,
        ),
        (
            "pub use /mid/Shape/{dot}\npub def shown: /mid/Shape = dot();",
            true,
        ),
        (
            "pub use /mid/Shape/*\npub def shown: /mid/Shape = dot();",
            true,
        ),
        ("pub def shown: /mid/Shape = /leaf/Shape/dot();", false),
        (
            "use /leaf/{Shape}\npub def shown: Shape = Shape/dot();",
            false,
        ),
        (
            "use /{leaf}\npub def shown: /mid/Shape = leaf/Shape/dot();",
            false,
        ),
        (
            "pub use /{leaf}\npub def shown: /mid/Shape = leaf/Shape/dot();",
            false,
        ),
        (
            "mod own {\n    use /{leaf}\n    pub def shown: /mid/Shape = leaf/Shape/dot();\n}\npub def shown: /mid/Shape = own/shown;",
            false,
        ),
    ] {
        let root = tree(
            "facade",
            &[
                (
                    "curios.toml",
                    &format!("{compiler}name = \"app\"\n\n[dependencies]\n{}", row("mid")),
                ),
                ("lib.crs", library),
                (
                    "exe.crs",
                    "/std/print(match /app/shown | dot() => \"dot\" | line() => \"line\" end)",
                ),
                (
                    "mid/curios.toml",
                    &format!(
                        "{compiler}name = \"mid\"\n\n[dependencies]\n{}",
                        row("leaf")
                    ),
                ),
                ("mid/lib.crs", "pub use /leaf/{Shape}\n"),
                (
                    "mid/leaf/curios.toml",
                    &format!("{compiler}name = \"leaf\"\n"),
                ),
                (
                    "mid/leaf/lib.crs",
                    "pub induct Shape: pub Type\n| dot()\n| line()\nend\n",
                ),
            ],
        );

        match reached {
            true => assert_eq!(run(&root, None), b"dot", "{library}"),
            false => {
                let (entry, units) = resolved(&root, None);
                let (entrypoint, loader, _source) =
                    open_entrypoint(&entry, None).expect("the entry parses");
                let error = Fold::new(&Judging::default(), &units, None)
                    .compile(&entrypoint, &loader, &mut |_| {}, &mut |_| {})
                    .map(|_| ())
                    .expect_err(library)
                    .to_string();
                assert!(
                    error.contains("`leaf` is mounted by this compilation"),
                    "{library}: {error}"
                );
            }
        }
    }
}

/// Another unit is no declaration of the module that stands at the root, so a program's top level reaches one by its slash alone, as every module does: the standard library, a dependency and the package's own library, in a term and in a `use`. What a `use` brought in is a name of the module's own.
#[test]
fn another_unit_is_reached_by_its_slash_alone_at_the_top_level_too() {
    let compiler = format!("compiler = \"{}\"\n", env!("CARGO_PKG_VERSION"));
    let app = format!("{compiler}name = \"app\"\n\n[dependencies]\ndep = {{ path = \"dep\" }}\n");
    let dep = format!("{compiler}name = \"dep\"\n");
    for (written, answer) in [
        ("/std/print(/dep/said())", Ok("dep")),
        ("/std/print(/app/said())", Ok("app")),
        ("use /{std, dep}\nstd/print(dep/said())", Ok("dep")),
        // What a module exports is a name of its own, a unit too.
        (
            "mod own {\n    pub use /{dep}\n    pub use dep/{said}\n}\n/std/print(own/said())",
            Ok("dep"),
        ),
        ("std/print(\"x\")", Err("std")),
        ("/std/print(dep/said())", Err("dep")),
        ("/std/print(app/said())", Err("app")),
        ("use dep/{said}\n/std/print(said())", Err("dep")),
        ("use std/*\nprint(\"x\")", Err("std")),
        (
            "mod own {\n    use /*\n    pub def one: /std/Str = dep/said();\n}\n/std/print(own/one)",
            Err("dep"),
        ),
    ] {
        let root = tree(
            "slash_alone",
            &[
                ("curios.toml", &app),
                ("lib.crs", "pub def said() -> /std/Str => \"app\";\n"),
                ("exe.crs", written),
                ("dep/curios.toml", &dep),
                ("dep/lib.crs", "pub def said() -> /std/Str => \"dep\";\n"),
            ],
        );

        match answer {
            Ok(answer) => assert_eq!(run(&root, None), answer.as_bytes(), "{written}"),
            Err(unit) => {
                let (entry, units) = resolved(&root, None);
                let (entrypoint, loader, _source) =
                    open_entrypoint(&entry, None).expect("the entry parses");
                let error = Fold::new(&Judging::default(), &units, None)
                    .compile(&entrypoint, &loader, &mut |_| {}, &mut |_| {})
                    .map(|_| ())
                    .expect_err(written)
                    .to_string();
                assert!(
                    error.contains(&format!("`{unit}` is not in scope"))
                        && error.contains(&format!("write it absolute, or `use /{{{unit}}}`")),
                    "{written}: {error}"
                );
            }
        }
    }
}

/// The head of an exported `use` is something the module declares or exports, so a unit or an import there is told by the path to write, and by no `use`, which would not mend it.
#[test]
fn an_exported_use_over_another_unit_is_told_the_path_to_write() {
    for source in [
        "pub use std/{Nat}\n/std/print(\"\")",
        "mod own {\n    pub use std/{Nat}\n}\n/std/print(\"\")",
        "mod own {\n    use /{std}\n    pub use std/{Nat}\n}\n/std/print(\"\")",
    ] {
        let report = error(source);
        assert!(
            report.contains("`std` is not in scope\n│  did you mean `/std`?\n│\n"),
            "{source}: {report}"
        );
    }
    typecheck("pub use /std/{Nat}\n/std/print(\"\")").expect("the path it is told");
}

/// A loose program is compiled against the prelude and nothing else: it names `/std`, and `/sys`, the root beneath it, stays the standard library's own.
#[test]
fn a_loose_program_names_std_and_is_refused_sys() {
    let root = tree(
        "e2e-loose-scope",
        &[
            ("std.crs", "/std/print(\"std\")\n"),
            (
                "sys.crs",
                "let _mode = /sys/open_mode/read;\n\n/std/print(\"sys\")\n",
            ),
        ],
    );

    assert_eq!(
        run(&root, Some(root.join("std.crs").to_str().unwrap())),
        b"std"
    );

    let (entry, units) = resolved(&root, Some(root.join("sys.crs").to_str().unwrap()));
    let (entrypoint, loader, _source) = open_entrypoint(&entry, None).expect("the entry parses");
    let refusal = Fold::new(&Judging::default(), &units, None)
        .compile(&entrypoint, &loader, &mut |_| {}, &mut |_| {})
        .map(|_| ())
        .expect_err("a loose program cannot name /sys")
        .to_string();
    assert!(
        refusal.contains("`sys` is internal to the standard library"),
        "{refusal}"
    );
}

/// The orphan rule between two roots, neither of them the standard library and neither the entry.
///
/// Every other orphan fixture sets an entry program against `/std`, the one pairing a real project never meets trouble in. Here `base` declares a concept and a type, and `app`'s library — which depends on `base` and owns neither — declares the witness: the refusal that keeps two independent packages from each claiming one key. The control keys the same concept on a type `app` declares, which the rule's second clause admits, and the program runs through it.
#[test]
fn a_package_may_not_witness_anothers_concept_at_anothers_type() {
    let base = "pub concept Tag(A: Type): pub Type {\n    tag(A) -> /std/Nat,\n}\n\npub induct Thing: pub Type\n| mk()\nend\n";
    let manifest =
        "name = \"app\"\n\n[dependencies]\nbase = { member = true }\n\n[executables]\napp = {}\n";
    let package = |name: &str, library: &str, program: &str| {
        tree(
            name,
            &[
                (
                    "curios.toml",
                    concat!(
                        "compiler = \"",
                        env!("CARGO_PKG_VERSION"),
                        "\"\nmembers = [\"app\", \"base\"]\n"
                    ),
                ),
                ("base/curios.toml", "name = \"base\"\n"),
                ("base/lib.crs", base),
                ("app/curios.toml", manifest),
                ("app/lib.crs", library),
                ("app/app.crs", program),
            ],
        )
    };

    let orphan = package(
        "e2e-orphan",
        "use /base/{Tag, Thing}\n\nsatisfy Tag(Thing) {\n    tag(_) => 1,\n}\n",
        "/std/print(\"unreached\")\n",
    );
    let (entry, units) = resolved(&orphan.join("app"), None);
    let (entrypoint, loader, _source) = open_entrypoint(&entry, None).expect("the entry parses");
    let refusal = Fold::new(&Judging::default(), &units, None)
        .compile(&entrypoint, &loader, &mut |_| {}, &mut |_| {})
        .map(|_| ())
        .expect_err("a package owning neither the concept nor the type declares no witness")
        .to_string();
    assert!(
        refusal.contains("a witness of `Tag` for the head `Thing`"),
        "{refusal}"
    );

    let owned = package(
        "e2e-orphan-control",
        "use /base/{Tag}\n\npub induct Mine: pub Type\n| mk()\nend\n\nsatisfy Tag(Mine) {\n    tag(_) => 7,\n}\n\npub def seven: /std/Nat = Tag/tag(Mine/mk());\n",
        "/std/print(/std/Nat/to_str(/app/seven))\n",
    );
    assert_eq!(run(&owned.join("app"), None), b"7");
}

/// **A cached unit and a freshly elaborated one produce the same program**, and changing the terms invalidates.
///
/// The dependency is what gets stored here: the handle is told of no executable, so the unit of the entry's own declarations has no object. So the third run below is the one that matters: it reuses a verdict reached in the first, and has to agree with it. The middle run is the control that says the cabinet is keyed on content rather than merely written to, since an edited dependency must not be answered from it.
#[test]
fn a_stored_verdict_produces_the_program_a_fresh_one_does() {
    let root = tree(
        "e2e-cache",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\", \"base\"]\n"
                ),
            ),
            ("base/curios.toml", "name = \"base\"\n"),
            ("base/lib.crs", "pub def answer : /std/Nat = 42;\n"),
            (
                "app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nbase = { member = true }\n\n[executables]\napp = {}\n",
            ),
            ("app/app.crs", "/std/print(/std/Nat/to_str(/base/answer))\n"),
        ],
    );
    let app = root.join("app");
    let verdicts = Verdicts::at(Cabinet::of(&root, None));

    let cold = cached(&app, None, Some(&verdicts));
    assert_eq!(cold, b"42");
    assert!(
        Cabinet::of(&root, None).objects().is_dir(),
        "the dependency's verdict is recorded"
    );

    // Keyed on content: an edited dependency is a different unit, whatever is in the cabinet.
    fs::write(
        root.join("base/lib.crs"),
        "pub def answer : /std/Nat = 7;\n",
    )
    .unwrap();
    assert_eq!(
        cached(&app, None, Some(&Verdicts::at(Cabinet::of(&root, None)))),
        b"7"
    );

    // And restoring the content restores the verdict — the run this whole half exists for.
    fs::write(
        root.join("base/lib.crs"),
        "pub def answer : /std/Nat = 42;\n",
    )
    .unwrap();
    assert_eq!(
        cached(&app, None, Some(&Verdicts::at(Cabinet::of(&root, None)))),
        cold
    );
}

/// Registration through a library unit and the cabinet: a dependency's `test` declaration is an item of its unit, so the unit that carries it is filed on the cold compile and restored on the warm one — a schema the field broke would fail loudly here.
#[test]
fn a_library_test_declaration_rides_through_the_cabinet() {
    let root = tree(
        "e2e-test-decl",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\", \"base\"]\n"
                ),
            ),
            ("base/curios.toml", "name = \"base\"\n"),
            (
                "base/lib.crs",
                "use /std/{Nat, Test}\npub def answer: Nat = 42;\ntest answer_holds =>\n    Test/assert(\"the answer is forty-two\", answer == 42);\n",
            ),
            (
                "app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nbase = { member = true }\n\n[executables]\napp = {}\n",
            ),
            ("app/app.crs", "/std/print(/std/Nat/to_str(/base/answer))\n"),
        ],
    );
    let app = root.join("app");
    let verdicts = Verdicts::at(Cabinet::of(&root, None));

    assert_eq!(cached(&app, None, Some(&verdicts)), b"42");
    assert!(
        Cabinet::of(&root, None).objects().is_dir(),
        "the dependency's verdict is recorded"
    );
    assert_eq!(
        cached(&app, None, Some(&Verdicts::at(Cabinet::of(&root, None)))),
        b"42"
    );
}

/// An umbrella of three libraries and a program: `app` depends on `alpha` and on `beta`, which do not name each other, and its library reads a declaration of each.
fn siblings(name: &str) -> Temporary {
    tree(
        name,
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"app\", \"alpha\", \"beta\"]\n"
                ),
            ),
            ("alpha/curios.toml", "name = \"alpha\"\n"),
            ("alpha/lib.crs", "pub def one : /std/Nat = 1;\n"),
            ("beta/curios.toml", "name = \"beta\"\n"),
            ("beta/lib.crs", "pub def two : /std/Nat = 2;\n"),
            (
                "app/curios.toml",
                "name = \"app\"\n\n[dependencies]\nalpha = { member = true }\nbeta = { member = true }\n\n[executables]\napp = {}\n",
            ),
            (
                "app/lib.crs",
                "pub def sum : /std/Nat = /std/Nat/add(/alpha/one, /beta/two);\n",
            ),
            ("app/app.crs", "/std/print(/std/Nat/to_str(/app/sum))\n"),
        ],
    )
}

/// A unit is addressed by who it is, and believed on the units it could have read: an edit to one of two packages that do not name each other leaves the other's unit reused, and the unit that depends on both is compiled over the one it filed, each stage asking again what it read of the package that moved.
#[test]
fn an_edit_to_one_package_leaves_a_sibling_it_cannot_read_reused() {
    let root = siblings("e2e-siblings");
    let app = root.join("app");
    let filed = || Verdicts::at(Cabinet::of(&root, None));

    assert_eq!(
        folded(&app, None, &filed()),
        ["compiling /alpha", "compiling /beta", "compiling /app"]
    );
    assert_eq!(
        folded(&app, None, &filed()),
        ["reused /alpha", "reused /beta", "reused /app"]
    );

    fs::write(root.join("alpha/lib.crs"), "pub def one : /std/Nat = 3;\n").unwrap();
    assert_eq!(
        folded(&app, None, &filed()),
        ["recompiling /alpha", "reused /beta", "recompiling /app"],
        "a sibling was compiled again, or a dependent compiled whole after a dependency it had a baseline for"
    );
    assert_eq!(cached(&app, None, Some(&filed())), b"5");
}

/// A unit two folds reach after different others is filed once: `left` depends on `alpha` and `beta`, `right` on `beta` alone, and the `/beta` the first fold filed is the one the second is handed, though the first took `/alpha` ahead of it.
#[test]
fn a_unit_reached_after_different_others_is_filed_once() {
    let root = tree(
        "e2e-shared",
        &[
            (
                "curios.toml",
                concat!(
                    "compiler = \"",
                    env!("CARGO_PKG_VERSION"),
                    "\"\nmembers = [\"left\", \"right\", \"alpha\", \"beta\"]\n"
                ),
            ),
            ("alpha/curios.toml", "name = \"alpha\"\n"),
            ("alpha/lib.crs", "pub def one : /std/Nat = 1;\n"),
            ("beta/curios.toml", "name = \"beta\"\n"),
            ("beta/lib.crs", "pub def two : /std/Nat = 2;\n"),
            (
                "left/curios.toml",
                "name = \"left\"\n\n[dependencies]\nalpha = { member = true }\nbeta = { member = true }\n\n[executables]\nleft = {}\n",
            ),
            (
                "left/left.crs",
                "/std/print(/std/Nat/to_str(/std/Nat/add(/alpha/one, /beta/two)))\n",
            ),
            (
                "right/curios.toml",
                "name = \"right\"\n\n[dependencies]\nbeta = { member = true }\n\n[executables]\nright = {}\n",
            ),
            (
                "right/right.crs",
                "/std/print(/std/Nat/to_str(/beta/two))\n",
            ),
        ],
    );
    let filed = || Verdicts::at(Cabinet::of(&root, None));

    assert_eq!(
        folded(&root.join("left"), None, &filed()),
        ["compiling /alpha", "compiling /beta"]
    );
    assert_eq!(
        folded(&root.join("right"), None, &filed()),
        ["reused /beta"],
        "a unit filed after another it cannot read was not the one a fold without that other is handed"
    );
    assert_eq!(
        folded(&root.join("left"), None, &filed()),
        ["reused /alpha", "reused /beta"]
    );
}

/// A library header that is there and cannot be followed is the package's library still: `curios test` takes it as a subject, whose compilation reports the file, where a package with no header has no subject to run.
#[test]
fn a_library_header_that_leads_nowhere_is_still_a_test_subject() {
    let manifest = format!(
        "compiler = \"{}\"\nname = \"app\"\n",
        env!("CARGO_PKG_VERSION")
    );
    let root = tree("e2e-test-dangling-header", &[("curios.toml", &manifest)]);
    unix::fs::symlink("nowhere.crs", root.join("lib.crs")).unwrap();
    let selection = Selection::of(Sought::Nothing, None, &root, &Overlay::default(), None)
        .expect("a governed package");

    let subjects = test_subjects(selection).expect("the package's subjects");
    assert_eq!(subjects.len(), 1);
}

/// The one test subject of the package at `root`, as `curios test` selects it: its library.
fn library(root: &Path) -> TestSubject {
    let selection = Selection::of(Sought::Nothing, None, root, &Overlay::default(), None)
        .expect("a governed package");
    start_test_engine();
    let mut subjects = test_subjects(selection).expect("the package is a test subject");

    subjects.remove(0)
}

/// A test subject compiled for a browser is laid out as a page: the three files of its own and the gateway its row names beside them, the program named after the subject, and the loader importing the gateway.
#[test]
fn a_test_subject_is_laid_out_as_a_page_for_a_browser() {
    let gateway = "export const twice = (n) => n * 2n;\n";
    let manifest = format!(
        "compiler = \"{compiler}\"\nname = \"app\"\n\n[foreign.dom.browser]\npath = \"web/dom.js\"\nhash = \"f1:{}\"\n\n[foreign.dom.answers]\ndouble = \"twice\"\n",
        digest(gateway.as_bytes()),
        compiler = env!("CARGO_PKG_VERSION")
    );
    let root = tree(
        "e2e-test-page",
        &[
            ("curios.toml", &manifest),
            (
                "lib.crs",
                "use /std/{Nat, Test}\n\npub foreign double(Nat) -> Nat;\n\ntest doubling => Test/equal(double(21)!, 42);\n",
            ),
            ("web/dom.js", gateway),
        ],
    );
    let subject = library(&root);

    let tested = subject
        .compile::<BrowserModule>(
            &Judging::default(),
            None,
            &[Qualifier::empty()],
            |_| {},
            |_| {},
            |_| {},
        )
        .expect("the subject compiles");
    let files = tested
        .page(&subject)
        .expect("the page is laid out")
        .expect("a test is selected");

    assert_eq!(tested.scheduled().count(), 1);
    assert_eq!(
        files.keys().collect::<Vec<_>>(),
        ["index.html", "index.js", "index.wasm", "web/dom.js"]
    );
    let loader = String::from_utf8(files["index.js"].clone()).unwrap();
    assert!(
        loader.contains("name: \"app\",")
            && loader.contains("import * as gateway0 from \"./web/dom.js\";"),
        "{loader}"
    );
}

/// A test reaching a row that states no browser table is refused where the page is laid out, naming the row and the table, as `compile --target browser` refuses a program reaching it.
#[test]
fn a_test_subject_reaching_a_row_with_no_browser_table_is_refused_naming_the_table() {
    let manifest = format!(
        "compiler = \"{compiler}\"\nname = \"app\"\n\n[foreign.native.native]\npath = \"plugin.wasm\"\nhash = \"f1:{}\"\n\n[foreign.native.answers]\ndouble = \"double\"\n",
        digest(b""),
        compiler = env!("CARGO_PKG_VERSION")
    );
    let root = tree(
        "e2e-test-page-refused",
        &[
            ("curios.toml", &manifest),
            (
                "lib.crs",
                "use /std/{Nat, Test}\n\npub foreign double(Nat) -> Nat;\n\ntest doubling => Test/equal(double(21)!, 42);\n",
            ),
            ("plugin.wasm", ""),
        ],
    );
    let subject = library(&root);

    let tested = subject
        .compile::<BrowserModule>(
            &Judging::default(),
            None,
            &[Qualifier::empty()],
            |_| {},
            |_| {},
            |_| {},
        )
        .expect("the subject compiles");
    let refusal = tested.page(&subject).unwrap_err().render();

    assert!(
        refusal.contains(
            "`/app/double` is answered by the foreign row `native` of `/app`\n│  that row states no `[foreign.native.browser]`\n│  the browser target has nothing to link for it"
        ),
        "{refusal}"
    );
}
