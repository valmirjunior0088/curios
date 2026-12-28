//! What `curios curate` and `curios pin` do to the machine they fetch on: the repository the command runs in is left as it was, and the user's configuration of `git` decides nothing about what a commit delivers.
//!
//! Here rather than beside the fetch, because each case is an environment the command inherits, and a suite sets one only on a process it starts.

use {
    curios::CABINET,
    curios_common::{fill, test_support::*},
    std::{
        fs,
        os::{unix, unix::fs::PermissionsExt},
        path::{Path, PathBuf},
        process::{Command, Output},
    },
};

/// What `git` reads for a repository that is not the one a fixture names, cleared from every command a case starts: a suite run from a hook would otherwise hand its own repository to the fixtures.
const INHERITED: [&str; 3] = ["GIT_DIR", "GIT_INDEX_FILE", "GIT_WORK_TREE"];

fn write(root: &Path, path: &str, contents: &str) {
    let path = root.join(path);
    fs::create_dir_all(path.parent().expect("a file written has a parent"))
        .expect("the test's directory is made");
    fs::write(path, contents).expect("the test's file is written");
}

/// `program` in `directory`, under the configuration at `configuration` and no system's.
fn command(program: &str, directory: &Path, configuration: &Path) -> Command {
    let mut command = Command::new(program);
    command
        .current_dir(directory)
        .env_remove(CABINET)
        .env("GIT_CONFIG_GLOBAL", configuration)
        .env("GIT_CONFIG_NOSYSTEM", "1");
    for variable in INHERITED {
        command.env_remove(variable);
    }

    command
}

/// Run `git` with `arguments` in `directory`, a fixture's step that must succeed, answering what it printed.
fn git(directory: &Path, configuration: &Path, arguments: &[&str]) -> String {
    let output = command("git", directory, configuration)
        .args(["-c", "user.name=probe", "-c", "user.email=probe@example"])
        .args(arguments)
        .output()
        .expect("run git");
    assert!(output.status.success(), "git {arguments:?}: {output:?}");

    String::from_utf8(output.stdout).expect("git prints text")
}

/// A repository at `root`'s `name`, holding a package of that name and `files` beside its manifest in one commit, served as a `file://` URL.
fn origin(root: &Path, configuration: &Path, name: &str, files: &[(&str, &str)]) -> String {
    let origin = root.join(name);
    write(
        &origin,
        "curios.toml",
        &fill!(
            concat!(
                "compiler = \"",
                env!("CARGO_PKG_VERSION"),
                "\"\nname = \"${name}\"\n"
            ),
            name
        ),
    );
    for (path, contents) in files {
        write(&origin, path, contents);
    }
    git(&origin, configuration, &["init", "--quiet"]);
    git(&origin, configuration, &["add", "."]);
    git(&origin, configuration, &["commit", "--quiet", "-m", "one"]);

    format!("file://{}", origin.display())
}

/// A package named `app` at `root`'s `app`, depending on nothing yet.
fn app(root: &Path) -> PathBuf {
    let app = root.join("app");
    write(
        &app,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );

    app
}

/// Run `curios` with `arguments` in `directory`, under the configuration at `configuration`.
fn curios(directory: &Path, configuration: &Path, arguments: &[&str]) -> Output {
    command(env!("CARGO_BIN_EXE_curios"), directory, configuration)
        .args(arguments)
        .output()
        .expect("run the compiler")
}

/// A mirror the user's configuration names for an address delivers what a delivered package's row asks of it, a directory of this machine included, and each fetch is told beside the address its row states.
#[test]
fn a_users_own_mirror_delivers_a_publishers_row() {
    let root = Temporary::new("cli-curate", "mirror");
    let configuration = root.join("gitconfig");
    write(&root, "gitconfig", "");
    let url = origin(&root, &configuration, "dep", &[("lib.crs", "")]);
    let pinned = |app: &Path, name: &str, url: &str| {
        let arguments = ["pin", "dependency", name, "--git", url, "--rev", "HEAD"];
        let pinned = curios(app, &configuration, &arguments);
        assert!(pinned.status.success(), "{pinned:?}");
    };

    // What a publisher would write of `dep`: its row as a pin leaves one, at an address nothing answers.
    let project = app(&root);
    pinned(&project, "dep", &url);
    let published = fs::read_to_string(project.join("curios.toml"))
        .expect("the manifest a pin wrote")
        .replace("name = \"app\"", "name = \"mid\"")
        .replace(&url, "https://mirror.invalid/dep");
    let mid = origin(
        &root,
        &configuration,
        "mid",
        &[("curios.toml", &published), ("lib.crs", "")],
    );
    fs::remove_dir_all(project.join(".curios")).expect("what the pin filed is taken away");
    let project = app(&root);
    pinned(&project, "mid", &mid);

    write(
        &root,
        "gitconfig",
        &fill!(
            "[url \"file://${root}/\"]\n\tinsteadOf = https://mirror.invalid/\n",
            root = root.display()
        ),
    );
    let curated = curios(&project, &configuration, &["curate"]);

    assert!(curated.status.success(), "{curated:?}");
    let told = String::from_utf8(curated.stderr).expect("a transcript is text");
    assert!(
        told.contains("Fetching `/dep` (https://mirror.invalid/dep)\n"),
        "{told}"
    );

    // A row of the project's own for that tree is of use with nothing naming the package, and `check` leaves it be, where it would have `mid`'s deleted.
    write(&project, "lib.crs", "");
    pinned(&project, "dep", &url);
    let checked = curios(&project, &configuration, &["check"]);
    let found = String::from_utf8(checked.stdout).expect("a report is text");
    assert!(found.contains("`mid` is never used"), "{found}");
    assert!(!found.contains("`dep` is never used"), "{found}");
}

/// Where `curl` is not installed, a module `wget` fails to fetch is refused with what `wget` said of it.
#[test]
fn a_module_wget_fails_to_fetch_is_refused_with_its_reason() {
    let root = Temporary::new("cli-pin", "wget");
    let configuration = root.join("gitconfig");
    write(&root, "gitconfig", "");
    let app = app(&root);
    // Alone on `PATH`: a `wget` that fails, and says why unless it was told to be quiet.
    write(
        &root,
        "bin/wget",
        "#!/bin/sh\ncase \" $* \" in *\" --quiet \"*) ;; *) echo 'no route to that host' >&2 ;; esac\nexit 4\n",
    );
    fs::set_permissions(root.join("bin/wget"), fs::Permissions::from_mode(0o755))
        .expect("the stand-in is made a program");

    let refused = command(env!("CARGO_BIN_EXE_curios"), &app, &configuration)
        .env("PATH", root.join("bin"))
        .args(["pin", "foreign", "m", "--target", "native"])
        .args(["--url", "https://example.invalid/m.wasm"])
        .output()
        .expect("run the compiler");

    assert_eq!(refused.status.code(), Some(1), "{refused:?}");
    let told = String::from_utf8(refused.stderr).expect("a report is text");
    assert!(told.contains("no route to that host"), "{told}");
}

/// The names a module exports are shown and obeyed by no terminal: an escape sequence in one is drawn, and a line's end ends no line of the report.
#[test]
fn what_a_module_exports_is_shown_and_steers_nothing() {
    let root = Temporary::new("cli-pin", "steering");
    let configuration = root.join("gitconfig");
    write(&root, "gitconfig", "");
    let app = app(&root);
    // A module of one memory, exported as `name`: its header and memory section, then its export section.
    let name = b"quiet\x1b[2J\nloud";
    let length = u8::try_from(name.len()).expect("a short name");
    let module = [
        &b"\0asm\x01\0\0\0\x05\x03\x01\0\x01\x07"[..],
        &[length + 4, 1, length],
        name,
        &[2, 0],
    ]
    .concat();
    fs::write(app.join("module.wasm"), module).expect("the module is written");

    let pinned = curios(
        &app,
        &configuration,
        &[
            "pin",
            "foreign",
            "quiet",
            "--target",
            "native",
            "--path",
            "module.wasm",
        ],
    );

    let told = String::from_utf8(pinned.stderr).expect("a transcript is text");
    assert!(
        told.contains("exports: quiet\u{241B}[2J\u{240A}loud\n"),
        "{told}"
    );
    assert!(!told.contains('\x1b'), "{told}");
}

/// A `curate` run where `git` has set `GIT_DIR` and `GIT_INDEX_FILE`, as it does for a hook of a linked worktree and for `git rebase --exec`, fetches into a repository of its own: the one those name keeps its `HEAD`, its index and its remotes.
#[test]
fn a_curate_leaves_the_repository_it_runs_in_as_it_was() {
    let root = Temporary::new("cli-curate", "environment");
    let configuration = root.join("gitconfig");
    write(&root, "gitconfig", "");
    let url = origin(&root, &configuration, "dep", &[("lib.crs", "")]);
    let app = app(&root);

    let pinned = curios(
        &app,
        &configuration,
        &["pin", "dependency", "dep", "--git", &url, "--rev", "HEAD"],
    );
    assert!(pinned.status.success(), "{pinned:?}");
    fs::remove_dir_all(app.join(".curios")).unwrap();
    git(&app, &configuration, &["init", "--quiet"]);
    git(&app, &configuration, &["add", "curios.toml"]);
    git(&app, &configuration, &["commit", "--quiet", "-m", "app"]);
    let state = || {
        (
            git(&app, &configuration, &["rev-parse", "HEAD"]),
            git(&app, &configuration, &["symbolic-ref", "HEAD"]),
            git(&app, &configuration, &["remote"]),
            fs::read(app.join(".git/index")).unwrap(),
        )
    };
    let before = state();

    let curated = command(env!("CARGO_BIN_EXE_curios"), &app, &configuration)
        .arg("curate")
        .env("GIT_DIR", app.join(".git"))
        .env("GIT_INDEX_FILE", app.join(".git/index"))
        .output()
        .expect("run the compiler");

    assert!(curated.status.success(), "{curated:?}");
    assert_eq!(state(), before);
}

/// One commit delivers one tree whatever the user's configuration of `git` makes of a checkout — converting line endings, or running a filter the repository's attributes name — so a pin holds on every machine; and a symbolic link is refused whether or not `core.symlinks` would have checked one out as a file.
#[test]
fn one_commit_delivers_one_tree_whatever_the_configuration() {
    let root = Temporary::new("cli-curate", "configuration");
    let configuration = root.join("gitconfig");
    write(&root, "gitconfig", "");
    let url = origin(
        &root,
        &configuration,
        "dep",
        &[
            (".gitattributes", "*.crs filter=shout\n"),
            ("lib.crs", "pub def said = 1;\n"),
        ],
    );
    let app = app(&root);
    let pinned = curios(
        &app,
        &configuration,
        &["pin", "dependency", "dep", "--git", &url, "--rev", "HEAD"],
    );
    assert!(pinned.status.success(), "{pinned:?}");

    for configured in [
        "[core]\n\tautocrlf = true\n",
        "[filter \"shout\"]\n\tsmudge = tr a-z A-Z\n\tclean = cat\n",
    ] {
        write(&root, "gitconfig", configured);
        fs::remove_dir_all(app.join(".curios")).unwrap();

        let curated = curios(&app, &configuration, &["curate"]);

        assert!(curated.status.success(), "{configured}: {curated:?}");
    }

    let link = root.join("link");
    write(&root, "gitconfig", "");
    origin(&root, &configuration, "link", &[("lib.crs", "")]);
    unix::fs::symlink("lib.crs", link.join("alias.crs")).unwrap();
    git(&link, &configuration, &["add", "alias.crs"]);
    git(&link, &configuration, &["commit", "--quiet", "-m", "two"]);
    let link = format!("file://{}", link.display());

    for configured in ["", "[core]\n\tsymlinks = false\n"] {
        write(&root, "gitconfig", configured);

        let refused = curios(
            &app,
            &configuration,
            &["pin", "dependency", "link", "--git", &link, "--rev", "HEAD"],
        );
        let said = String::from_utf8_lossy(&refused.stderr);

        assert_eq!(refused.status.code(), Some(1), "{configured}: {refused:?}");
        assert!(
            said.contains("`link`: refused") && said.contains("\nsymbolic link\n"),
            "{configured}: {said}"
        );
        assert!(
            said.contains(&format!(
                "the tree fetched from `{link}` at `HEAD` holds `alias.crs`"
            )),
            "{configured}: {said}"
        );
    }
}

/// A module is described before its pin is written, so a pin whose write is refused has said what it read: here a module the package carries, in a directory the manifest cannot be rewritten in.
#[test]
fn a_pin_whose_write_is_refused_has_described_what_it_read() {
    let root = Temporary::new("cli-curate", "described");
    let configuration = root.join("gitconfig");
    write(&root, "gitconfig", "");
    let app = app(&root);
    write(&app, "m.wasm", "\0asm\x01\0\0\0");
    fs::set_permissions(&app, fs::Permissions::from_mode(0o555)).unwrap();

    let refused = curios(
        &app,
        &configuration,
        &[
            "pin", "foreign", "m", "--target", "native", "--path", "m.wasm",
        ],
    );
    fs::set_permissions(&app, fs::Permissions::from_mode(0o755)).unwrap();
    let said = String::from_utf8_lossy(&refused.stderr);

    assert_eq!(refused.status.code(), Some(1), "{refused:?}");
    assert!(
        said.contains("`m`: 8 bytes, a WebAssembly module"),
        "{said}"
    );
    assert!(said.contains("unwritable file"), "{said}");
}

/// `--check` exits 1 where the pin would remove a key, as where it would set one, and the pin says each key it removes: a row stating a leftover `url` beside the `path` it keeps.
#[test]
fn a_pin_says_the_key_it_removes() {
    let root = Temporary::new("cli-curate", "removed");
    let configuration = root.join("gitconfig");
    write(&root, "gitconfig", "");
    let app = app(&root);
    write(&app, "m.wasm", "\0asm\x01\0\0\0");
    let pinned = curios(
        &app,
        &configuration,
        &[
            "pin", "foreign", "m", "--target", "native", "--path", "m.wasm",
        ],
    );
    assert!(pinned.status.success(), "{pinned:?}");
    let manifest = fs::read_to_string(app.join("curios.toml")).unwrap();
    fs::write(
        app.join("curios.toml"),
        manifest.replace(
            "path = \"m.wasm\"\n",
            "path = \"m.wasm\"\nurl = \"https://e.com/m.wasm\"\n",
        ),
    )
    .unwrap();
    let refresh = |check: &[&str]| {
        let mut arguments = vec!["pin", "foreign", "m", "--target", "native", "--refresh"];
        arguments.extend(check);
        let output = curios(&app, &configuration, &arguments);

        (
            output.status.code(),
            String::from_utf8_lossy(&output.stderr).into_owned(),
        )
    };

    let (checked, said) = refresh(&["--check"]);
    assert_eq!(checked, Some(1), "{said}");
    assert!(said.contains("would change"), "{said}");
    assert!(
        said.contains("url: https://e.com/m.wasm → removed"),
        "{said}"
    );

    let (pinned, said) = refresh(&[]);
    assert_eq!(pinned, Some(0), "{said}");
    assert!(said.contains("recorded"), "{said}");
    assert!(
        said.contains("url: https://e.com/m.wasm → removed"),
        "{said}"
    );
    assert!(
        !fs::read_to_string(app.join("curios.toml"))
            .unwrap()
            .contains("url")
    );
}

/// A command run inside a delivered tree writes nothing there, so the project that pinned the tree still holds it: what is kept goes to the cabinet that delivered it, and what would be emitted within the tree is refused, by default or named, before anything is compiled. The control puts it outside.
#[test]
fn a_command_inside_a_delivered_tree_leaves_it_as_it_was_fetched() {
    let root = Temporary::new("cli-curate", "inside");
    let configuration = root.join("gitconfig");
    write(&root, "gitconfig", "");
    let url = origin(
        &root,
        &configuration,
        "dep",
        &[
            ("lib.crs", "pub def said : /std/Nat = 1;\n"),
            ("exe.crs", "/std/print(\"\")\n"),
        ],
    );
    let app = app(&root);
    write(&app, "lib.crs", "pub def same : /std/Nat = /dep/said;\n");
    let pinned = curios(
        &app,
        &configuration,
        &["pin", "dependency", "dep", "--git", &url, "--rev", "HEAD"],
    );
    assert!(pinned.status.success(), "{pinned:?}");
    let delivered = fs::read_dir(app.join(".curios/cabinet/sources/c1"))
        .unwrap()
        .next()
        .expect("the tree the pin delivered")
        .unwrap()
        .path();
    let held = || {
        let held = curios(&app, &configuration, &["check"]);
        assert!(held.status.success(), "{held:?}");
    };
    held();

    for arguments in [["check"], ["run"]] {
        let ran = curios(&delivered, &configuration, &arguments);
        assert!(ran.status.success(), "{arguments:?}: {ran:?}");
        held();
    }
    for arguments in [
        &["compile"][..],
        &["compile", "--output", "dep"],
        &["document"],
        &["document", "--output", "made/for/it"],
        &["document", "--std", "site"],
    ] {
        let refused = curios(&delivered, &configuration, arguments);
        assert!(!refused.status.success(), "{arguments:?}: {refused:?}");
        let said = String::from_utf8(refused.stderr).unwrap();
        assert!(
            said.contains("output in a delivered tree"),
            "{arguments:?}: {said}"
        );
    }
    let site = root.join("site").display().to_string();
    let elsewhere = curios(&delivered, &configuration, &["document", "--output", &site]);
    assert!(elsewhere.status.success(), "{elsewhere:?}");

    assert!(!delivered.join(".curios").exists());
    held();
}
