//! What the repository's own task files hold of the rules `README.md` states, and what the workflows hold of them.

use {
    crate::*,
    std::{
        collections::{BTreeMap, BTreeSet},
        env, fs, iter,
        path::{Path, PathBuf},
        process::{self, Command},
    },
    xtask::{
        GivenValues, Instruction, Item, Name, Piece, Setting, Step, Tool, Word, dotted, perform,
        schedule, spelled,
    },
};

/// The check workflow, whose jobs are the machines the steps run on.
const CHECK_WORKFLOW: &str = include_str!("../../.github/workflows/check.yml");

/// The release workflow, whose jobs build what a release publishes and publish it.
const RELEASE_WORKFLOW: &str = include_str!("../../.github/workflows/release.yml");

/// Cargo's own configuration, whose aliases are the commands a person types.
const CARGO_CONFIG: &str = include_str!("../../.cargo/config.toml");

/// The root manifest, whose members' tests the compiler's step and the jig's divide between them.
const MANIFEST: &str = include_str!("../../Cargo.toml");

/// The lock file, which says what version of `wasm-bindgen` the bundle builds against.
const LOCK: &str = include_str!("../../Cargo.lock");

/// `curios-profile`'s build script, which names the Perfetto release it takes the trace schema at.
const PROFILE_BUILD: &str = include_str!("../../curios-profile/build.rs");
const UNICODE_BUILD: &str = include_str!("../../curios-unicode/build.rs");
const BINARYEN_BUILD: &str = include_str!("../../curios-binaryen/build.rs");

/// The repository's task files, read in its setting.
fn tree() -> Tree {
    read(&checkout().unwrap()).unwrap()
}

/// The text of `word`, each value in it `{}`.
fn shown(word: &Word) -> String {
    word.0
        .iter()
        .map(|piece| match piece {
            Piece::Text(text) => text.clone(),
            Piece::Value(_) | Piece::Joined { .. } => "{}".to_string(),
        })
        .collect()
}

/// Every string of every command of the steps `group` holds, each value in it `{}` and a list's strings among them.
fn commands_of<'a>(tree: &'a Tree, group: &str) -> Vec<(&'a Step, Vec<String>)> {
    tree.steps_of(&[group.to_string()])
        .into_iter()
        .flat_map(|step| {
            let step = &tree.steps[step];
            step.run
                .iter()
                .filter_map(move |instruction| match instruction {
                    Instruction::Command { items, .. } => Some(items),
                    Instruction::Write { .. } => None,
                })
                .map(move |items| {
                    (
                        step,
                        items
                            .iter()
                            .flat_map(|item| match item {
                                Item::Word(word) => vec![shown(word)],
                                Item::Each { words, .. } => words
                                    .iter()
                                    .map(|marked| {
                                        marked
                                            .around
                                            .iter()
                                            .map(shown)
                                            .collect::<Vec<_>>()
                                            .join("{}")
                                    })
                                    .collect(),
                            })
                            .collect(),
                    )
                })
        })
        .collect()
}

/// The words after `cargo xtask` of every line of `workflow` that runs this program, each a command on a line of its own: a step's `run:`, or a line of a `run: |` block.
fn tasks_of(workflow: &str) -> Vec<&str> {
    workflow
        .lines()
        .map(str::trim)
        .filter(|line| !line.starts_with('#') && line.contains("cargo xtask"))
        .map(|line| {
            line.strip_prefix("run: ")
                .unwrap_or(line)
                .strip_prefix("cargo xtask ")
                .unwrap_or_else(|| panic!("not one command on a line of its own: {line}"))
        })
        .collect()
}

/// The steps the task `words` names, as the parser reads it from the command line.
fn scheduled(tree: &Tree, words: &str) -> Vec<usize> {
    let matches = command(&checkout().unwrap(), tree)
        .try_get_matches_from(["cargo xtask"].into_iter().chain(words.split(' ')))
        .unwrap_or_else(|error| panic!("cargo xtask {words}\n{error}"));
    let Asked { name, .. } = asked(tree, &matches);

    schedule(tree, &name)
}

/// Whether `pattern`, as nextest reads a `package(…)`, names `package`: a prefix where it ends with `*`, and the name itself otherwise.
fn names(pattern: &str, package: &str) -> bool {
    assert!(
        !pattern
            .trim_end_matches('*')
            .contains(['*', '?', '[', '=', '~', '/', '#']),
        "`{pattern}` is a pattern this test cannot read"
    );
    match pattern.strip_suffix('*') {
        Some(prefix) => package.starts_with(prefix),
        None => package == pattern,
    }
}

/// The tests of every member of the workspace are run by one step, the compiler's, through the patterns `package` stands for where none is given, or the jig's, through the ones its command names: a crate added under either prefix is tested with no list to edit, and one under neither is named here.
#[test]
fn every_member_is_tested_by_the_compiler_s_step_or_the_jig_s_alone() {
    let tree = tree();
    let package = vec!["compiler".to_string(), "package".to_string()];
    let compiler = tree.given[&package]
        .else_
        .iter()
        .flatten()
        .map(shown)
        .collect::<Vec<_>>();
    let jig = commands_of(&tree, "jig")
        .into_iter()
        .flat_map(|(_, strings)| strings)
        .filter_map(|string| {
            let pattern = string.strip_prefix("package(")?.strip_suffix(')')?;

            Some(pattern.to_string())
        })
        .collect::<Vec<_>>();
    assert!(!compiler.is_empty() && jig.len() == 1, "{jig:?}");

    let manifest = MANIFEST.parse::<toml_edit::DocumentMut>().unwrap();
    let root = checkout().unwrap().root;
    for member in manifest["workspace"]["members"].as_array().unwrap() {
        let member = member.as_str().unwrap();
        let own = fs::read_to_string(root.join(member).join("Cargo.toml"))
            .unwrap()
            .parse::<toml_edit::DocumentMut>()
            .unwrap();
        let name = own["package"]["name"].as_str().unwrap();
        let taken = |patterns: &[String]| patterns.iter().any(|pattern| names(pattern, name));

        assert!(
            taken(&compiler) != taken(&jig),
            "`{name}` is tested by the compiler's step: {}, and by the jig's: {}",
            taken(&compiler),
            taken(&jig)
        );
    }
}

/// The binaries the manifest `own` of the member at `directory` builds, each by its name with its root file: the ones a `[[bin]]` states, and the ones Cargo finds, `src/main.rs` under the package's name and each file or directory of `src/bin`.
fn binaries(directory: &Path, own: &toml_edit::DocumentMut) -> Vec<(String, PathBuf)> {
    let package = own["package"]["name"].as_str().unwrap();
    let mut binaries = own
        .get("bin")
        .and_then(|stated| stated.as_array_of_tables())
        .into_iter()
        .flatten()
        .map(|stated| {
            (
                stated["name"].as_str().unwrap().to_string(),
                directory.join(stated["path"].as_str().unwrap()),
            )
        })
        .collect::<Vec<_>>();
    let found = fs::read_dir(directory.join("src/bin"))
        .into_iter()
        .flatten()
        .map(|entry| entry.unwrap().path())
        .map(|entry| {
            let name = entry.file_stem().unwrap().to_str().unwrap().to_string();

            (
                name,
                if entry.is_dir() {
                    entry.join("main.rs")
                } else {
                    entry
                },
            )
        })
        .chain([(package.to_string(), directory.join("src/main.rs"))]);
    for (name, root) in found {
        if root.is_file() && binaries.iter().all(|(_, stated)| *stated != root) {
            binaries.push((name, root));
        }
    }

    binaries
}

/// Whether `file`, whose modules stand in the directory `beneath`, or one of them at any depth, holds a `#[test]`: whether the harness of the target it is the root of has one to run.
fn holds_a_test(file: &Path, beneath: &Path) -> bool {
    let text =
        fs::read_to_string(file).unwrap_or_else(|error| panic!("{}: {error}", file.display()));

    text.contains("#[test]")
        || text
            .lines()
            .filter_map(|line| {
                let (before, module) = line.trim().strip_suffix(';')?.split_once("mod ")?;

                (before.is_empty() || before.starts_with("pub")).then(|| beneath.join(module))
            })
            .any(|module| holds_a_test(&module.with_extension("rs"), &module))
}

/// Every binary of a member the compiler's step tests is one its command names, where the binary's own files hold a test. The command names its targets, so that the jig's programs are built by the step that runs their tests alone, and the tests of a binary it left out would be run by nothing.
#[test]
fn every_binary_that_holds_a_test_is_named_by_the_step_that_runs_it() {
    let tree = tree();
    let tested = tree.given[&vec!["compiler".to_string(), "package".to_string()]]
        .else_
        .iter()
        .flatten()
        .map(shown)
        .collect::<Vec<_>>();
    let named = commands_of(&tree, "compiler")
        .into_iter()
        .filter(|(_, words)| words.iter().any(|word| word == "nextest"))
        .flat_map(|(_, words)| {
            words
                .windows(2)
                .filter(|pair| pair[0] == "--bin")
                .map(|pair| pair[1].clone())
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>();
    let root = checkout().unwrap().root;
    let manifest = MANIFEST.parse::<toml_edit::DocumentMut>().unwrap();
    let mut held = 0;

    for member in manifest["workspace"]["members"].as_array().unwrap() {
        let directory = root.join(member.as_str().unwrap());
        let own = fs::read_to_string(directory.join("Cargo.toml"))
            .unwrap()
            .parse::<toml_edit::DocumentMut>()
            .unwrap();
        let package = own["package"]["name"].as_str().unwrap();
        if !tested.iter().any(|pattern| names(pattern, package)) {
            continue;
        }
        for (binary, root) in binaries(&directory, &own) {
            // A target's root declares its modules beside it, whatever its name, and any other file in the directory named after it.
            if holds_a_test(&root, root.parent().unwrap()) {
                held += 1;
                assert!(
                    named.iter().any(|pattern| names(pattern, &binary)),
                    "`{binary}` of `{package}` holds tests, and the step names {named:?}"
                );
            }
        }
    }

    assert!(held > 0, "`curios` holds tests of its own");
}

/// Every line of the check workflow that runs this program is a command the parser reads, and together they run every step the handoff runs: a step added to a subject and to no job fails here, and so does a job left spelling a task that is gone.
#[test]
fn every_step_the_handoff_runs_has_a_job() {
    let tree = tree();
    let mut run = BTreeSet::new();

    for words in tasks_of(CHECK_WORKFLOW) {
        run.extend(scheduled(&tree, words));
    }

    let handoff = vec!["handoff".to_string()];
    for step in schedule(&tree, &handoff) {
        if tree.steps[step].name != handoff {
            assert!(run.contains(&step), "{}", spelled(&tree.steps[step].name));
        }
    }
}

/// Every line of the release workflow that runs this program is a command the parser reads, so a step renamed or taken out fails here rather than at the release that runs it.
#[test]
fn every_task_the_release_runs_is_one_the_parser_reads() {
    let tree = tree();
    let tasks = tasks_of(RELEASE_WORKFLOW);

    assert!(!tasks.is_empty(), "the release runs this program");
    for words in tasks {
        scheduled(&tree, words);
    }
}

/// Each job of `workflow` by its name, with the lines that state it: those after `jobs:`, a job opening on its name two columns in.
fn jobs_of(workflow: &str) -> Vec<(&str, Vec<&str>)> {
    let mut jobs: Vec<(&str, Vec<&str>)> = Vec::new();
    for line in workflow.lines().skip_while(|line| *line != "jobs:").skip(1) {
        let opening = line
            .strip_prefix("  ")
            .filter(|rest| !rest.starts_with(' ') && !rest.starts_with('#'))
            .and_then(|rest| rest.strip_suffix(':'));
        match (opening, jobs.last_mut()) {
            (Some(name), _) => jobs.push((name, Vec::new())),
            (None, Some((_, lines))) => lines.push(line),
            (None, None) => {}
        }
    }

    jobs
}

/// Every job of either workflow that runs `cargo` installs the toolchain `rust-toolchain.toml` pins through the shared setup step before it, so no job leaves the toolchain to rustup's first `cargo`, which installs it with a warning and caches nothing.
#[test]
fn every_job_that_runs_cargo_installs_the_pinned_toolchain_first() {
    for (workflow, text) in [("check", CHECK_WORKFLOW), ("release", RELEASE_WORKFLOW)] {
        for (job, lines) in jobs_of(text) {
            let runs = |line: &&str| {
                let line = line.trim();
                !line.starts_with('#')
                    && line
                        .strip_prefix("run: ")
                        .unwrap_or(line)
                        .starts_with("cargo ")
            };
            let Some(cargo) = lines.iter().position(runs) else {
                continue;
            };
            let setup = lines
                .iter()
                .position(|line| line.trim() == "- uses: ./.github/actions/setup");

            assert!(
                setup.is_some_and(|setup| setup < cargo),
                "the {workflow} workflow's job `{job}` runs cargo before it installs the pinned toolchain"
            );
        }
    }
}

/// Every command of the subjects a change is iterated under that compiles the workspace and releases nothing builds all of it with every feature, so all of them share one build: a crate named to cargo alone is a feature set of its own, and all it stands on is compiled again for it. A build in release is a product's, as it ships; the native host's subject is one crate's build on a machine that checks no more, and is not among these.
#[test]
fn every_step_that_builds_no_product_shares_the_workspace_s_one_build() {
    let tree = tree();
    let mut held = 0;

    for group in [
        "compiler",
        "jig",
        "docs",
        "conformance",
        "format",
        "profile",
    ] {
        for (step, words) in commands_of(&tree, group) {
            let has = |sought: &str| words.iter().any(|word| word == sought);
            let builds = has("cargo") && !has("fmt") || has("nextest");
            if !builds || has("--release") {
                continue;
            }
            held += 1;
            assert!(
                has("--all-features") && !has("--package") && (has("--workspace") || has("--bin")),
                "{}: {words:?}",
                dotted(&step.name)
            );
        }
    }

    assert!(held > 8, "{held} commands were read");

    let config = CARGO_CONFIG.parse::<toml_edit::DocumentMut>().unwrap();
    for name in ["curios", "xboard", "xbench"] {
        assert_eq!(
            config["alias"][name].as_str(),
            Some(format!("run --bin {name} --all-features --").as_str()),
            "`cargo {name}`"
        );
    }
}

/// Every command that compiles `curios-prelude` runs once the standard library's images are made: by `compiler prelude`, whose images its step consumes. The crate refuses to compile on any others, so a step that forgot them fails on the first tree that holds none. So does `curios-binaryen` without the library `compiler binaryen` files, which nothing is excused from.
///
/// Two are excused by name, which go on past what they cannot compile and have the rest to say: behind the images they would be silent over a checker that does not compile, or that refuses the library, where they lint and document it all the same.
#[test]
fn every_step_that_builds_the_compiler_consumes_what_its_crates_compile_on() {
    let tree = tree();
    let filed = |by: &str| {
        let maker = ["compiler".to_string(), by.to_string()];
        let maker = tree.steps.iter().find(|step| step.name == maker).unwrap();
        let [filed] = maker.produces.as_slice() else {
            panic!("`compiler {by}` files one thing: {:?}", maker.produces);
        };

        filed
    };
    let (images, library) = (filed("prelude"), filed("binaryen"));
    let mut held = 0;

    for group in tree.groups.keys().filter(|name| name.len() == 1) {
        for (step, words) in commands_of(&tree, &group[0]) {
            let named = |flag: &str| {
                words
                    .windows(2)
                    .find(|pair| pair[0] == flag)
                    .map(|pair| pair[1].as_str())
            };
            let builds = words.iter().any(|word| word == "--workspace")
                || matches!(named("--bin"), Some("curios" | "xboard" | "xbench"))
                || matches!(named("--package"), Some("curios" | "curios-js"));
            if !builds {
                continue;
            }
            held += 1;
            // Everything but the browser's bundle, which optimizes nothing, links Binaryen's library.
            assert!(
                step.consumes.contains(library) || named("--package") == Some("curios-js"),
                "{}: {words:?}",
                dotted(&step.name)
            );
            if matches!(
                dotted(&step.name).as_str(),
                "compiler.lint.clippy" | "docs.build"
            ) {
                assert!(words.iter().any(|word| word == "--keep-going"), "{words:?}");
                continue;
            }
            assert!(
                step.consumes.contains(images),
                "{}: {words:?}",
                dotted(&step.name)
            );
        }
    }

    assert!(held > 12, "{held} commands were read");
}

/// Each member of the workspace by its name, with the members its `[dependencies]` name and the ones its `[build-dependencies]` do, a `target` table's among them.
fn members() -> BTreeMap<String, [BTreeSet<String>; 2]> {
    let root = checkout().unwrap().root;
    let workspace = MANIFEST.parse::<toml_edit::DocumentMut>().unwrap();
    let manifests = workspace["workspace"]["members"]
        .as_array()
        .unwrap()
        .iter()
        .map(|member| {
            let text = fs::read_to_string(root.join(member.as_str().unwrap()).join("Cargo.toml"));
            let manifest = text.unwrap().parse::<toml_edit::DocumentMut>().unwrap();

            (
                manifest["package"]["name"].as_str().unwrap().to_string(),
                manifest,
            )
        })
        .collect::<BTreeMap<_, _>>();

    manifests
        .iter()
        .map(|(name, manifest)| {
            let named = ["dependencies", "build-dependencies"].map(|table| {
                let targets = manifest
                    .get("target")
                    .and_then(|targets| targets.as_table_like())
                    .into_iter()
                    .flat_map(|targets| targets.iter().map(|(_, target)| target));

                iter::once(manifest.as_item())
                    .chain(targets)
                    .filter_map(|holder| holder.get(table)?.as_table_like())
                    .flat_map(|rows| rows.iter().map(|(row, _)| row.to_string()))
                    .filter(|row| manifests.contains_key(row))
                    .collect()
            });

            (name.clone(), named)
        })
        .collect()
}

/// No build script of the workspace links the front end, which `curios-core` is the foot of. Cargo resolves a script's dependencies apart from the program's, and keeps apart again what Clippy's wrapper compiles, so a script that reached it would compile the whole front end a second time in every build and a third in every lint.
#[test]
fn no_build_script_links_the_front_end() {
    let members = members();
    let reached = |from: &BTreeSet<String>| {
        let mut reached = from.clone();
        let mut pending = from.iter().cloned().collect::<Vec<_>>();
        while let Some(name) = pending.pop() {
            for next in members[&name].iter().flatten() {
                if reached.insert(next.clone()) {
                    pending.push(next.clone());
                }
            }
        }

        reached
    };

    for (name, [_, build]) in &members {
        let reached = reached(build);
        assert!(
            !reached.contains("curios-core"),
            "`{name}`'s build script links {reached:?}"
        );
    }

    // The walk finds the front end where it is linked, and the script that once linked it still takes crates of ours.
    let [library, _] = &members["curios-prelude-build"];
    let [_, script] = &members["curios-prelude"];
    assert!(reached(library).contains("curios-core") && !script.is_empty());
}

/// A lint goes on past a crate that fails, so one run reports every crate's errors rather than the first's.
#[test]
fn a_lint_goes_on_past_a_crate_that_fails() {
    let tree = tree();

    for group in ["compiler", "native", "jig"] {
        for (step, words) in commands_of(&tree, group) {
            if words.contains(&"clippy".to_string()) {
                assert!(
                    words.contains(&"--keep-going".to_string()),
                    "{}: {words:?}",
                    dotted(&step.name)
                );
            }
        }
    }
}

/// The version the tool `name`, written from the top without its dot, is fetched at.
fn version_of(tree: &Tree, name: &str) -> String {
    match &tree.tools[&name.split('.').map(str::to_string).collect::<Name>()] {
        Tool::Fetched(fetched) => fetched.version.clone(),
        Tool::Shipped { .. } => panic!("`{name}` is fetched itself"),
    }
}

/// The generator must match the `wasm-bindgen` crate the bundle is built against exactly, so the task files fetch it at the lock's version, and a bump of the crate fails here until the tool follows.
#[test]
fn the_bindings_generator_is_fetched_at_the_lock_s_version() {
    let lock = LOCK.parse::<toml_edit::DocumentMut>().unwrap();
    let locked = lock["package"]
        .as_array_of_tables()
        .unwrap()
        .iter()
        .find(|package| package["name"].as_str() == Some("wasm-bindgen"))
        .and_then(|package| package["version"].as_str())
        .unwrap();

    assert_eq!(version_of(&tree(), "tools.wasm-bindgen"), locked);
}

/// `profile query` asks Perfetto's own reader what a stream holds, so the task files fetch it at the release whose schema `curios-profile` generates its messages from, and a bump of the schema fails here until the reader follows.
#[test]
fn the_trace_reader_is_fetched_at_the_schema_s_release() {
    let release = PROFILE_BUILD
        .lines()
        .find_map(|line| {
            line.strip_prefix("const REVISION: &str = \"v")?
                .strip_suffix("\";")
        })
        .expect("curios-profile's build script names the release it takes the schema at");

    assert_eq!(version_of(&tree(), "tools.trace_processor_shell"), release);
}

/// A crate's build names the version of the data it reads, or of what a step built of that data, so the version the task files pin data at is the one that crate's build script names: a bump of either fails here until the other follows, rather than at a build that finds nothing of its version. What a build reads is kept beside its crate, and what a step reads, as Binaryen's source is, with the runner's own.
#[test]
fn data_a_crate_s_build_names_is_pinned_at_the_version_it_names() {
    let tree = tree();
    for (data, script, constant, beside) in [
        ("unicode", UNICODE_BUILD, "VERSION", Some("curios-unicode")),
        (
            "perfetto",
            PROFILE_BUILD,
            "REVISION",
            Some("curios-profile"),
        ),
        ("binaryen", BINARYEN_BUILD, "BINARYEN_VERSION", None),
    ] {
        let named = script
            .lines()
            .find_map(|line| {
                line.strip_prefix(&format!("const {constant}: &str = \""))?
                    .strip_suffix("\";")
            })
            .unwrap_or_else(|| panic!("the build script of `{data}`'s reader names `{constant}`"));
        let pinned = &tree.data[&vec!["data".to_string(), data.to_string()]];

        assert_eq!(pinned.version, named, "`data.{data}`");
        assert_eq!(pinned.beside.as_deref(), beside, "`data.{data}`");
    }
}

/// `clean` leaves the directories that hold people's work, `.claude` and `.learn` among them, with what git ignores inside one too, and removes every build product; with `--all` the scratchpads go as well, and never a worktree, a snapshot or the holder's name.
#[test]
fn clean_keeps_what_people_hold_and_removes_the_scratchpads_with_all() {
    let root = env::temp_dir().join(format!("clean-{}", process::id()));
    let _ = fs::remove_dir_all(&root);
    let products = ["target/x", "curios/.artifacts/x", "programs/out.wasm"];
    let held = [
        ".claude/leader",
        ".claude/snapshots/s/m.wasm",
        ".claude/worktrees/w/target/x",
        ".learn/notes.md",
        ".learn/first.wasm",
        ".codex/config",
        "untracked",
    ];
    let scratch = [
        ".claude/scratchpads/q/notes.md",
        ".claude/scratchpads/q/m.wasm",
        ".claude/scratchpads/q/.artifacts/x",
    ];
    for file in products.iter().chain(&held).chain(&scratch) {
        let file = root.join(file);
        fs::create_dir_all(file.parent().unwrap()).unwrap();
        fs::write(file, "x").unwrap();
    }
    fs::write(root.join(".gitignore"), include_str!("../../.gitignore")).unwrap();
    let made = Command::new("git")
        .args(["init", "--quiet"])
        .current_dir(&root)
        .status()
        .unwrap();
    let setting = Setting {
        root: root.clone(),
        ..checkout().unwrap()
    };
    // The task and its switch alone: a run of the whole tree first fetches the data the builds read.
    let written = include_str!("../tasks.toml")
        .parse::<toml_edit::DocumentMut>()
        .unwrap();
    let mut alone = toml_edit::DocumentMut::new();
    for key in ["what", "all", "held", "clean"] {
        alone.insert(key, written[key].clone());
    }
    let tree = Tree::parse(&setting, ("alone.toml", &alone.to_string()), &[]).unwrap();
    let left = |files: &[&str]| files.iter().filter(|file| root.join(file).exists()).count();

    let name = vec!["clean".to_string()];
    let kept = perform(&setting, &tree, &name, &GivenValues::new());
    let after = [left(&products), left(&held), left(&scratch)];
    let all = GivenValues::from([(vec!["all".to_string()], Vec::new())]);
    let cleared = perform(&setting, &tree, &name, &all);
    let after_all = [left(&products), left(&held), left(&scratch)];
    let _ = fs::remove_dir_all(&root);

    assert!(made.success(), "no repository was made to clean");
    assert_eq!((kept, after), (Ok(true), [0, held.len(), scratch.len()]));
    assert_eq!((cleared, after_all), (Ok(true), [0, held.len(), 0]));
}
