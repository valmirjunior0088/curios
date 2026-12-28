//! What `curios format` does at the command line: which files a target names — every file a package declares for none, a file itself, standard input for `-` — the width each is formatted within, and that `--check` writes nothing.

use {
    curios::CABINET,
    curios_common::test_support::*,
    curios_surface::MIN_LINE_WIDTH,
    std::{
        fs,
        io::{Read, Write},
        os::{fd::OwnedFd, unix, unix::fs::PermissionsExt},
        path::Path,
        process::{Command, Output, Stdio},
        thread,
        time::Duration,
    },
};

/// A directory of its own, shared with no other test and gone with it.
fn temporary(name: &str) -> Temporary {
    Temporary::new("cli-format", name)
}

fn write(root: &Path, path: &str, contents: &str) {
    let path = root.join(path);
    fs::create_dir_all(path.parent().expect("a file written has a parent"))
        .expect("the test's directory is made");
    fs::write(path, contents).expect("the test's file is written");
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

/// A declaration the formatter moves: indented where the canonical form puts it at the margin.
const UNFORMATTED: &str = "    pub let word: /std/Str = \"formatted\";\n";

/// A rewrite that fails leaves the source as it was: in a process that may write files of 1,024 bytes, which stands for a full disk, a longer text is refused, and the source keeps every byte with no staging file left beside it.
#[test]
fn a_rewrite_that_fails_leaves_the_source_whole() {
    let root = temporary("limit");
    let source = (0..60)
        .map(|index| format!("    pub let word_{index}: /std/Str = \"formatted\";\n"))
        .collect::<String>();
    write(&root, "long.crs", &source);

    // `ulimit -f` counts blocks of 512 bytes, and the signal the limit raises is ignored, which a program the shell becomes inherits, so the write answers its error.
    let limited = Command::new("sh")
        .env_remove(CABINET)
        .current_dir(&*root)
        .args([
            "-c",
            r#"trap '' XFSZ; ulimit -f 2; exec "$0" format long.crs"#,
            env!("CARGO_BIN_EXE_curios"),
        ])
        .output()
        .expect("run the compiler under a limit");

    assert_eq!(limited.status.code(), Some(1), "{limited:?}");
    assert!(
        String::from_utf8_lossy(&limited.stderr).contains("unwritable file"),
        "{limited:?}"
    );
    assert_eq!(fs::read_to_string(root.join("long.crs")).unwrap(), source);
    assert_eq!(fs::read_dir(&*root).unwrap().count(), 1);
}

/// An answer is written whole into a stream somebody else made non-blocking, as a build tool hands over an end of its own event loop's, though its reader comes late: what a pipe is answered.
#[test]
fn an_answer_is_written_whole_into_what_somebody_made_non_blocking() {
    let root = temporary("non-blocking");
    fs::create_dir_all(&*root).unwrap();
    // More than either stream holds.
    let source = format!("{}{UNFORMATTED}", "-- A line of its own.\n".repeat(1 << 16));
    let (near, mut far) = unix::net::UnixStream::pair().unwrap();
    near.set_nonblocking(true).unwrap();
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(&*root)
        .args(["format", "-"])
        .stdin(Stdio::piped())
        .stdout(OwnedFd::from(near))
        .stderr(Stdio::null())
        .spawn()
        .unwrap();
    let mut stdin = child.stdin.take().unwrap();
    stdin.write_all(source.as_bytes()).unwrap();
    drop(stdin);
    thread::sleep(Duration::from_millis(500));
    let mut read = Vec::new();
    far.read_to_end(&mut read).unwrap();

    assert!(child.wait().unwrap().success());
    assert!(read == curios(&root, &["format", "-"], &source).stdout);
}

/// A source reached by a symbolic link is rewritten where the link points: the link stays a link, and the file keeps its permissions.
#[test]
fn a_source_behind_a_link_stays_behind_it_with_its_permissions() {
    let root = temporary("link");
    write(&root, "kept/scratch.crs", UNFORMATTED);
    let kept = root.join("kept/scratch.crs");
    fs::set_permissions(&kept, fs::Permissions::from_mode(0o640)).unwrap();
    unix::fs::symlink("kept/scratch.crs", root.join("scratch.crs")).unwrap();

    let piped = curios(&root, &["format", "-"], UNFORMATTED);
    let rewritten = curios(&root, &["format", "scratch.crs"], "");
    assert!(
        rewritten.status.success(),
        "{}",
        String::from_utf8_lossy(&rewritten.stderr)
    );

    assert!(
        fs::symlink_metadata(root.join("scratch.crs"))
            .unwrap()
            .file_type()
            .is_symlink()
    );
    assert_eq!(
        fs::read_to_string(&kept).unwrap(),
        String::from_utf8_lossy(&piped.stdout)
    );
    assert_eq!(
        fs::metadata(&kept).unwrap().permissions().mode() & 0o777,
        0o640
    );
}

/// A source a link leads out of the project is not rewritten there, found or named, and neither is any other first; it is formatted by the name the refusal gives, and with nothing left to change in it the project is formatted.
#[test]
fn a_source_outside_the_project_is_not_rewritten_through_a_link() {
    let root = temporary("outside");
    for name in ["cloned", "mine"] {
        let manifest = format!(
            "compiler = \"{}\"\nname = \"{name}\"\n",
            env!("CARGO_PKG_VERSION")
        );
        write(&root, &format!("{name}/curios.toml"), &manifest);
    }
    let header = format!("    pub mod away\n{UNFORMATTED}");
    write(&root, "cloned/lib.crs", &header);
    write(&root, "mine/away.crs", UNFORMATTED);
    let cloned = root.join("cloned");
    unix::fs::symlink("../mine/away.crs", cloned.join("away.crs")).unwrap();
    unix::fs::symlink("../mine", cloned.join("sub")).unwrap();
    let away = root.join("mine/away.crs").display().to_string();
    let held = |path: &str| fs::read_to_string(root.join(path)).unwrap();

    for (arguments, shown) in [
        (&["format"][..], "away.crs"),
        (&["format", "lib.crs", "away.crs"][..], "away.crs"),
        (&["format", "sub/away.crs"][..], "sub/away.crs"),
    ] {
        let refused = curios(&cloned, arguments, "");
        let said = String::from_utf8_lossy(&refused.stderr);

        assert_eq!(refused.status.code(), Some(1), "{said}");
        assert!(
            said.contains("symbolic link")
                && said.contains(&format!("curios format {away}"))
                && said.contains(&format!("[error] {shown}")),
            "{said}"
        );
        assert_eq!(held("cloned/lib.crs"), header);
        assert_eq!(held("mine/away.crs"), UNFORMATTED);
    }

    let checked = curios(&cloned, &["format", "--check"], "");
    let said = String::from_utf8_lossy(&checked.stderr);
    assert!(said.contains("2 would change, 0 unchanged"), "{said}");

    let there = curios(&root, &["format", &away], "");
    assert!(there.status.success(), "{there:?}");
    let project = curios(&cloned, &["format"], "");
    assert!(project.status.success(), "{project:?}");
    assert_ne!(held("mine/away.crs"), UNFORMATTED);
    assert_ne!(held("cloned/lib.crs"), header);
}

/// No target is every file the governing package declares, so a file beside them that nothing declares is left as it is — and `--check` names what would change without writing it.
#[test]
fn no_target_formats_what_the_package_declares_and_nothing_else() {
    let root = temporary("package");
    write(
        &root,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    write(&root, "lib.crs", "pub mod util\n");
    write(&root, "util.crs", UNFORMATTED);
    write(&root, "stray.crs", UNFORMATTED);

    let checked = curios(&root, &["format", "--check"], "");
    let stderr = String::from_utf8_lossy(&checked.stderr);
    assert!(!checked.status.success(), "{stderr}");
    assert!(stderr.contains("util.crs"), "{stderr}");
    assert!(!stderr.contains("stray.crs"), "{stderr}");
    assert_eq!(
        fs::read_to_string(root.join("util.crs")).unwrap(),
        UNFORMATTED,
        "--check writes nothing"
    );

    let formatted = curios(&root, &["format"], "");
    assert!(
        formatted.status.success(),
        "{}",
        String::from_utf8_lossy(&formatted.stderr)
    );
    assert_ne!(
        fs::read_to_string(root.join("util.crs")).unwrap(),
        UNFORMATTED
    );
    assert_eq!(
        fs::read_to_string(root.join("stray.crs")).unwrap(),
        UNFORMATTED,
        "a file nothing declares is formatted only when named"
    );
}

/// `-` formats standard input onto standard output, exactly as the file form rewrites the same text.
#[test]
fn a_dash_formats_standard_input_onto_standard_output() {
    let root = temporary("stdin");
    write(&root, "scratch.crs", UNFORMATTED);

    let piped = curios(&root, &["format", "-"], UNFORMATTED);
    assert!(
        piped.status.success(),
        "{}",
        String::from_utf8_lossy(&piped.stderr)
    );

    let rewritten = curios(&root, &["format", "scratch.crs"], "");
    assert!(
        rewritten.status.success(),
        "{}",
        String::from_utf8_lossy(&rewritten.stderr)
    );
    assert_eq!(
        String::from_utf8_lossy(&piped.stdout),
        fs::read_to_string(root.join("scratch.crs")).unwrap()
    );
}

/// One subject at most is a text no file holds: a second is refused before anything is written, standard input being at its end where it is given again. The control is one such text beside a file, both formatted.
#[test]
fn a_second_text_no_file_holds_is_refused() {
    let root = temporary("given-twice");
    for subjects in [["-", "-"], ["-", "/dev/stdin"], ["/dev/stdin", "-"]] {
        for check in [&[][..], &["--check"]] {
            write(&root, "scratch.crs", UNFORMATTED);
            let arguments = [&["format"][..], check, &["scratch.crs"], &subjects].concat();
            let refused = curios(&root, &arguments, UNFORMATTED);
            let said = String::from_utf8_lossy(&refused.stderr);
            assert!(!refused.status.success(), "{arguments:?}: {said}");
            assert!(said.contains("surplus subject"), "{arguments:?}: {said}");
            assert!(refused.stdout.is_empty(), "{arguments:?}");
            assert_eq!(
                fs::read_to_string(root.join("scratch.crs")).unwrap(),
                UNFORMATTED,
                "{arguments:?}"
            );
        }
    }

    write(&root, "scratch.crs", UNFORMATTED);
    let both = curios(&root, &["format", "scratch.crs", "-"], UNFORMATTED);
    assert!(
        both.status.success(),
        "{}",
        String::from_utf8_lossy(&both.stderr)
    );
    assert_eq!(
        String::from_utf8_lossy(&both.stdout),
        fs::read_to_string(root.join("scratch.crs")).unwrap()
    );
}

/// Curios/Core the formatter moves: a definition whose body the canonical form writes on the line of its head.
const UNFORMATTED_CORE: &str = "let /one : #NatType =\n    1;\n";

/// `--core` reads standard input as Curios/Core, written onto standard output exactly as the file form rewrites the same text of a `.crsc`; without it the text is read as the program it is not, and beside a file it is refused, the file's name saying what it is written in, with nothing written.
#[test]
fn core_formats_standard_input_as_a_crsc_is_formatted() {
    let root = temporary("core");
    write(&root, "proof.crsc", UNFORMATTED_CORE);

    let piped = curios(&root, &["format", "--core", "-"], UNFORMATTED_CORE);
    assert!(
        piped.status.success(),
        "{}",
        String::from_utf8_lossy(&piped.stderr)
    );

    let rewritten = curios(&root, &["format", "proof.crsc"], "");
    assert!(
        rewritten.status.success(),
        "{}",
        String::from_utf8_lossy(&rewritten.stderr)
    );
    let canonical = fs::read_to_string(root.join("proof.crsc")).unwrap();
    assert_ne!(canonical, UNFORMATTED_CORE);
    assert_eq!(String::from_utf8_lossy(&piped.stdout), canonical);

    let as_a_program = curios(&root, &["format", "-"], UNFORMATTED_CORE);
    assert!(!as_a_program.status.success());

    write(&root, "proof.crsc", UNFORMATTED_CORE);
    let beside_a_file = curios(&root, &["format", "--core", "proof.crsc"], "");
    let stderr = String::from_utf8_lossy(&beside_a_file.stderr);
    assert!(!beside_a_file.status.success(), "{stderr}");
    assert!(stderr.contains("surplus flag"), "{stderr}");
    assert_eq!(
        fs::read_to_string(root.join("proof.crsc")).unwrap(),
        UNFORMATTED_CORE
    );
}

/// A declaration the default width keeps on one line and the narrowest breaks.
const WIDE: &str =
    "let total: Nat =\n    combine(first_argument, second_argument, third_argument);\n";

/// The narrowest width a file may be formatted within, as the flag spells it.
fn narrowest() -> String {
    MIN_LINE_WIDTH.to_string()
}

/// Whether every line of `text` is within the narrowest width.
fn narrow(text: &str) -> bool {
    text.lines()
        .all(|line| line.chars().count() <= MIN_LINE_WIDTH)
}

/// `--line-width` formats standard input and a file no package governs within it, the two alike, where the default leaves the text as it is.
#[test]
fn a_width_formats_standard_input_and_a_file_no_package_governs_within_it() {
    let root = temporary("width-loose");
    write(&root, "loose.crs", WIDE);

    let piped = curios(&root, &["format", "--line-width", &narrowest(), "-"], WIDE);
    let piped_text = String::from_utf8_lossy(&piped.stdout).into_owned();
    assert!(
        piped.status.success(),
        "{}",
        String::from_utf8_lossy(&piped.stderr)
    );
    assert_ne!(piped_text, WIDE);
    assert!(narrow(&piped_text), "{piped_text}");

    assert!(
        curios(&root, &["format", "--check", "loose.crs"], "")
            .status
            .success()
    );
    let rewritten = curios(
        &root,
        &["format", "--line-width", &narrowest(), "loose.crs"],
        "",
    );
    assert!(
        rewritten.status.success(),
        "{}",
        String::from_utf8_lossy(&rewritten.stderr)
    );
    assert_eq!(
        fs::read_to_string(root.join("loose.crs")).unwrap(),
        piped_text
    );
}

/// A package's files are formatted within the width its `[format]` states, whether the package is formatted whole or a file of it is named.
#[test]
fn a_package_formats_within_the_width_its_manifest_states() {
    let root = temporary("width-package");
    write(
        &root,
        "curios.toml",
        &format!(
            "compiler = \"{compiler}\"\nname = \"app\"\n\n[format]\nline-width = {MIN_LINE_WIDTH}\n",
            compiler = env!("CARGO_PKG_VERSION")
        ),
    );
    write(&root, "lib.crs", WIDE);

    let checked = curios(&root, &["format", "--check", "lib.crs"], "");
    assert!(
        !checked.status.success(),
        "the file is wider than its package states"
    );

    let formatted = curios(&root, &["format"], "");
    assert!(
        formatted.status.success(),
        "{}",
        String::from_utf8_lossy(&formatted.stderr)
    );
    let written = fs::read_to_string(root.join("lib.crs")).unwrap();
    assert_ne!(written, WIDE);
    assert!(narrow(&written), "{written}");
    assert!(
        curios(&root, &["format", "--check", "lib.crs"], "")
            .status
            .success()
    );
}

/// `--line-width` reaches no file a package governs, since the package states its own: the command is refused before any subject is written, the one no package governs included.
#[test]
fn a_width_is_refused_for_a_file_a_package_governs_before_anything_is_written() {
    let root = temporary("width-governed");
    write(
        &root,
        "app/curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    write(&root, "app/lib.crs", UNFORMATTED);
    write(&root, "loose.crs", UNFORMATTED);

    let refused = curios(
        &root,
        &[
            "format",
            "--line-width",
            &narrowest(),
            "loose.crs",
            "app/lib.crs",
        ],
        "",
    );
    let stderr = String::from_utf8_lossy(&refused.stderr);
    assert!(!refused.status.success(), "{stderr}");
    assert!(
        stderr.contains("the package `app` takes its format from"),
        "{stderr}"
    );
    for file in ["loose.crs", "app/lib.crs"] {
        assert_eq!(
            fs::read_to_string(root.join(file)).unwrap(),
            UNFORMATTED,
            "{file}"
        );
    }
}

/// `text` with every attribute code taken out.
fn stripped(text: &str) -> String {
    let mut stripped = String::new();
    let mut rest = text;

    while let Some((before, coded)) = rest.split_once("\x1b[") {
        stripped.push_str(before);
        rest = coded.split_once('m').map_or("", |(_, after)| after);
    }
    stripped.push_str(rest);

    stripped
}

/// Colour is a layer over what a command reports: asked for, it paints a subject bold and what went wrong red, over bytes that are the plain report's once the codes are taken out; and a pipe, which is no terminal, is written none unless it is asked for.
#[test]
fn a_painted_report_stripped_of_its_codes_is_the_plain_one() {
    let root = temporary("painted");
    write(&root, "loose.crs", "let x:/std/Nat=1;\nx\n");
    write(&root, "broken.crs", "let = ;\n");
    let reported = |color: &[&str]| {
        let arguments = [color, &["format", "--check", "loose.crs", "broken.crs"]].concat();
        let output = curios(&root, &arguments, "");
        assert!(!output.status.success());

        String::from_utf8(output.stderr).unwrap()
    };

    let plain = reported(&["--color", "never"]);
    assert!(
        plain.starts_with(
            "Formatted `loose.crs`: would change\nFormatted `broken.crs`: refused\n\n"
        ),
        "{plain}"
    );
    assert_eq!(reported(&[]), plain, "a pipe is written no code");

    let painted = reported(&["--color", "always"]);
    assert!(
        painted.starts_with(
            "Formatted \x1b[1m`loose.crs`\x1b[0m: would change\nFormatted \x1b[1m`broken.crs`\x1b[0m: \x1b[31mrefused\x1b[0m\n\n"
        ),
        "{painted:?}"
    );
    assert_eq!(stripped(&painted), plain);
}

/// A match the default keeps on one line, of two arms.
const DECIDED: &str = "let f(n: Nat) -> Nat =>\n    match n | 0 => 1 | p + 1 => p end;\n";

/// `--flat-match-arms` and `--flat-match-width` hold a match on standard input to what they state, and a manifest's `[format]` holds a package's file to the same: a match of more arms than stated, or wider than the span, is broken. A flat match wider than its lines is refused, by the flag on the command line and by the key in the manifest.
#[test]
fn a_flat_match_is_stated_by_a_flag_and_by_a_manifest_alike() {
    let root = temporary("flat-match");
    write(&root, "loose.crs", DECIDED);
    let kept = |text: &str| {
        text.lines()
            .any(|line| line.trim_start().starts_with("match n |"))
    };

    let unchanged = curios(&root, &["format", "-"], DECIDED);
    assert!(kept(&String::from_utf8_lossy(&unchanged.stdout)));
    for flags in [["--flat-match-arms", "1"], ["--flat-match-width", "0"]] {
        let piped = curios(&root, &["format", flags[0], flags[1], "-"], DECIDED);
        let text = String::from_utf8_lossy(&piped.stdout);
        assert!(
            piped.status.success(),
            "{}",
            String::from_utf8_lossy(&piped.stderr)
        );
        assert!(!kept(&text), "{flags:?}: {text}");
    }

    let past = curios(
        &root,
        &[
            "format",
            "--line-width",
            &narrowest(),
            "--flat-match-width",
            "70",
            "-",
        ],
        DECIDED,
    );
    let stderr = String::from_utf8_lossy(&past.stderr);
    assert!(!past.status.success(), "{stderr}");
    assert!(stderr.contains("--flat-match-width"), "{stderr}");

    let compiler = env!("CARGO_PKG_VERSION");
    write(
        &root,
        "app/curios.toml",
        &format!("compiler = \"{compiler}\"\nname = \"app\"\n\n[format]\nflat-match-arms = 1\n"),
    );
    write(&root, "app/lib.crs", DECIDED);
    let rewritten = curios(&root.join("app"), &["format", "lib.crs"], "");
    assert!(
        rewritten.status.success(),
        "{}",
        String::from_utf8_lossy(&rewritten.stderr)
    );
    assert!(!kept(
        &fs::read_to_string(root.join("app/lib.crs")).unwrap()
    ));

    write(
        &root,
        "app/curios.toml",
        &format!(
            "compiler = \"{compiler}\"\nname = \"app\"\n\n[format]\nline-width = 50\nflat-match-width = 70\n"
        ),
    );
    let refused = curios(&root.join("app"), &["format", "--check"], "");
    let stderr = String::from_utf8_lossy(&refused.stderr);
    assert!(!refused.status.success(), "{stderr}");
    assert!(stderr.contains("`70` is past `50`"), "{stderr}");
}
