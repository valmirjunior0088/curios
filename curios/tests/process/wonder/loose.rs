//! `curios wonder` over a file and where it is checked: placed in the unit whose `mod` lines reach it, or alone — a file no `mod` declares, a module on standard input, an entry of declarations alone, a loose module's rungs, whatever its stem, and the modules beside it.

use {super::test_support::*, std::fs};

/// A file is placed in the unit that declares it: the executable compiles against its library, so `/app/util/word` resolves — which it would not standalone — and a module of the library is checked as the library, reporting at the module's own path.
#[test]
fn a_file_is_placed_in_its_unit() {
    let root = project("placed");

    let executable = curios(&root, &["check", "app.crs"], "");
    assert!(executable.status.success());
    assert_eq!(stdout(&executable), "", "the executable sees its library");

    write(&root, "util.crs", "pub def word : /std/Str = 1;\n");
    let module = curios(&root, &["check", "util.crs"], "");
    assert_eq!(
        module.status.code(),
        Some(1),
        "an error is reported, and exits as a refusal"
    );
    let text = stdout(&module);
    assert!(text.contains("type mismatch"), "{text}");
    assert!(text.contains("util.crs:1:27"), "{text}");
}

/// A file under a package that no `mod` reaches is in no unit, so it is checked on its own, as a unit of its own where it is written as a module, with nothing said of that, on a cold cabinet and on a warm one alike, since placement walks the headers and not the record of a compile. Declaring it puts it in the library.
#[test]
fn a_file_no_mod_declares_is_checked_on_its_own() {
    let root = project("undeclared");
    write(&root, "stray.crs", "pub def w : /std/Str = 1;\n");

    let cold = curios(&root, &["check", "stray.crs"], "");
    assert_eq!(cold.status.code(), Some(1));
    let text = stdout(&cold);
    assert!(
        text.starts_with("type mismatch"),
        "checked on its own, and nothing said of it: {text}"
    );
    assert!(text.contains("stray.crs:1:24"), "{text}");

    // Warm: the library is served from the cabinet, and placement still walks the headers.
    let built = curios(&root, &["run", "app"], "");
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let warm = curios(&root, &["check", "stray.crs"], "");
    assert_eq!(stdout(&warm), text);

    write(&root, "lib.crs", "pub mod util\npub mod stray\n");
    let declared = curios(&root, &["check", "stray.crs"], "");
    assert!(
        stdout(&declared).contains("stray.crs:1:24"),
        "its own error, read as the library's: {}",
        stdout(&declared)
    );
}

/// Text on standard input written as a module is checked as one, as a loose file is — a unit of its own — so its items are answered one by one; a rung past a unit's needs a program, and refuses it as written as a module.
#[test]
fn a_module_on_standard_input_is_checked_as_a_unit_of_its_own() {
    let root = temporary("stdin-module");
    fs::create_dir_all(&root).unwrap();
    let module = "pub def w : /std/Str = 1;\n";

    let answered = curios(&root, &["check", "-"], module);
    assert_eq!(answered.status.code(), Some(1));
    let text = stdout(&answered);
    assert!(text.contains("└─ [error] <stdin>:1:24"), "{text}");

    let staged = curios(&root, &["wonder", "--stage", "anf", "-"], module);
    let refusal = String::from_utf8_lossy(&staged.stderr);
    assert_eq!(staged.status.code(), Some(1), "{refusal}");
    assert!(staged.stdout.is_empty());
    assert!(
        refusal.contains(
            "not a program\n│  this text is written as a module\n│  it has no final term to compile a program from\n└─ [error] <stdin>"
        ),
        "{refusal}"
    );
}

/// A loose module is reprinted at the rungs a unit has, as a library's file is — `text` its own text parsed, `core` its lowering and `core-elab` its elaborated declarations, each named from the root — and a rung past them, rooted at a program's entry, refuses it as written as a module.
#[test]
fn a_loose_module_is_reprinted_at_a_units_rungs_and_no_other() {
    let root = temporary("loose-rungs");
    fs::create_dir_all(&root).unwrap();
    let module = "pub def double(n: /std/Nat) -> /std/Nat =>\n    n + n;\n";
    write(&root, "double.crs", module);

    for (subject, stdin) in [("double.crs", ""), ("-", module)] {
        let rung = |name: &str| curios(&root, &["wonder", "--stage", name, subject], stdin);

        let text = rung("text");
        assert!(text.status.success(), "{subject}: {}", stdout(&text));
        assert_eq!(stdout(&text), module, "{subject}");
        for name in ["core", "core-elab"] {
            let reprinted = rung(name);
            let printed = stdout(&reprinted);
            assert!(reprinted.status.success(), "{subject} at {name}: {printed}");
            assert!(
                printed.starts_with("def /double: "),
                "{subject} at {name}: {printed}"
            );
        }

        let past = rung("anf");
        let refusal = String::from_utf8_lossy(&past.stderr);
        assert_eq!(past.status.code(), Some(1), "{subject}: {refusal}");
        assert!(past.stdout.is_empty(), "{subject}");
        assert!(
            refusal.starts_with("not a program\n"),
            "{subject}: {refusal}"
        );
    }
}

/// A module holding an item that could not be read is reprinted at the rungs its text and its lowering make, the item's report on standard error, as a program is that a later stage refuses: the answer is on standard output alone and the exit is 0. The rung elaboration makes is refused by that report.
#[test]
fn a_module_holding_an_unread_item_is_reprinted_with_its_report_beside_it() {
    let root = temporary("unread-rungs");
    fs::create_dir_all(&root).unwrap();
    let module = "pub def lost: /std/Nat = ;\npub def kept: /std/Nat = 2;\n";
    let rung = |name: &str| {
        let ran = curios(&root, &["wonder", "--stage", name, "-"], module);
        let told = String::from_utf8_lossy(&ran.stderr).into_owned();

        (stdout(&ran), told, ran.status.code())
    };

    let (text, told, code) = rung("text");
    assert!(text.starts_with("pub def lost: /std/Nat = ;\n"), "{text}");
    assert!(text.contains("pub def kept: "), "{text}");
    assert_eq!(code, Some(0));
    assert!(told.contains("└─ [error] <stdin>:1:26"), "{told}");

    let (core, told, code) = rung("core");
    assert!(
        core.starts_with("def /kept: ") && !core.contains("lost"),
        "{core}"
    );
    assert_eq!(code, Some(0));
    assert!(told.contains("└─ [error] <stdin>:1:26"), "{told}");

    let (elaborated, told, code) = rung("core-elab");
    assert_eq!((elaborated.as_str(), code), ("", Some(1)));
    assert!(told.contains("└─ [error] <stdin>:1:26"), "{told}");
}

/// An answer that counts or lists witnesses over a module holding a `satisfy` that could not be read is short of it and says so, the item's report on standard error beside it: at `--name`, at its listing, at the declaration's text and at a place that names it, and the exit is 0. A rung past the text elaborates the module, which is refused for the item it could not read. A witness read and then refused is counted, and an item that could have been no witness is not told.
#[test]
fn an_answer_short_of_a_witness_that_was_not_read_says_so() {
    let root = temporary("unread-witness");
    fs::create_dir_all(&root).unwrap();
    let asked = |last: &str, question: &[&str]| {
        write(
            &root,
            "two.crs",
            &format!(
                "pub struct One: pub Type {{ value: /std/Nat }}\npub struct Two: pub Type {{ value: /std/Nat }}\nsatisfy /std/Show(One) {{ show(x) => \"one\" }}\n{last}\npub def z: /std/Nat = 1;\n"
            ),
        );
        let ran = curios(&root, question, "");
        assert_eq!(ran.status.code(), Some(0), "{last}: {question:?}");
        let answered = stdout(&ran);
        let (count, _) = answered
            .split_once("witnesses: ")
            .and_then(|(_, rest)| rest.split_once(" in scope"))
            .unwrap_or_else(|| panic!("{answered}"));

        (
            count.parse::<usize>().expect("a count"),
            String::from_utf8_lossy(&ran.stderr).into_owned(),
        )
    };

    for question in [
        &["wonder", "--name", "/std/Show", "two.crs"][..],
        &["wonder", "--name", "/std/Show", "--witnesses", "two.crs"],
        &[
            "wonder",
            "--name",
            "/std/Show",
            "--stage",
            "text",
            "two.crs",
        ],
        &["wonder", "--at", "two.crs:3:14"],
    ] {
        let (short, told) = asked("satisfy /std/Show(Two) { show(x) => }", question);
        assert!(told.contains("[error] two.crs:4:"), "{question:?}: {told}");

        for (last, more) in [
            ("satisfy /std/Show(Two) { show(x) => \"two\" }", 1),
            ("satisfy /std/Show(Two) { show(x) => \"a\" + 1 }", 1),
            ("pub def lost: /std/Nat = ;", 0),
        ] {
            let (whole, told) = asked(last, question);
            assert_eq!(whole, short + more, "{question:?}: {last}");
            assert!(!told.contains("[error]"), "{question:?}: {last}: {told}");
        }
    }
}

/// A declared executable is a program by its declaration, so an entry of declarations alone is refused by the program grammar, in its words, whichever command reads it: the check answers the refusal and `run` stops on it, one sentence in both.
#[test]
fn an_entry_of_declarations_alone_is_refused_for_its_term_by_every_reader() {
    let root = project("termless-entry");
    write(&root, "app.crs", "pub def w : /std/Str = \"a\";\n");
    let refusal = "a program closes with one term, the description it performs, and this text ends before one";

    let checked = curios(&root, &["check", "app.crs"], "");
    assert_eq!(checked.status.code(), Some(1));
    let answered = stdout(&checked);
    assert!(answered.contains(refusal), "{answered}");
    assert!(answered.contains("app.crs:2:1"), "{answered}");

    let ran = curios(&root, &["run", "app"], "");
    let stopped = String::from_utf8_lossy(&ran.stderr);
    assert_eq!(ran.status.code(), Some(1), "{stopped}");
    assert!(stopped.contains(refusal), "{stopped}");
}

/// A file's stem is no part of a name, so a module whose stem no identifier spells is checked, tested and asked about as any other.
#[test]
fn a_module_file_is_answered_whatever_its_stem() {
    let root = temporary("stemless");
    write(
        &root,
        "my-file.crs",
        "use /std/{Nat, Test}\n\npub def double(n: Nat) -> Nat =>\n    n * 2;\n\ntest holds =>\n    Test/assert(\"it holds\", true);\n",
    );

    let checked = curios(&root, &["check", "my-file.crs"], "");
    assert!(checked.status.success(), "{}", stdout(&checked));

    let tested = curios(&root, &["test", "my-file.crs"], "");
    let narrated = String::from_utf8_lossy(&tested.stderr);
    assert!(tested.status.success(), "{narrated}");
    assert!(
        narrated.contains("Tested `/holds`: passed in "),
        "{narrated}"
    );

    let named = stdout(&curios(
        &root,
        &["wonder", "--name", "/double", "my-file.crs"],
        "",
    ));
    assert!(named.starts_with("/double\n"), "{named}");
}

/// The modules beside a file checked on its own are named from the root, as those beside a program are: the file's stem is no part of a name.
#[test]
fn a_loose_modules_file_modules_are_named_from_the_root() {
    let root = temporary("loose-beside");
    write(&root, "main.crs", "pub mod util\n");
    write(
        &root,
        "util.crs",
        "pub def word: /std/Str =\n    \"beside\";\n",
    );
    let asked = |path: &str| curios(&root, &["wonder", "--name", path, "main.crs"], "");

    let named = stdout(&asked("/util/word"));
    assert!(named.starts_with("/util/word\n"), "{named}");

    let stemmed = asked("/main/util/word");
    assert_eq!(stemmed.status.code(), Some(1), "{}", stdout(&stemmed));
}

/// A question about a place narrates how the check of its file ended, as a question about a name does. The lowering answers a place whatever elaboration said after it, so a file one declaration of which is refused answers the place and closes as refused, beside the line a clean file gets; a file's classes are asked the same way.
#[test]
fn a_question_about_a_place_narrates_how_its_files_check_ended() {
    let root = temporary("refused-place");
    write(
        &root,
        "broke.crs",
        "pub def fine : /std/Nat = 1;\n\npub def wrong : /std/Str = 1;\n",
    );
    write(&root, "clean.crs", "pub def fine : /std/Nat = 1;\n");

    for question in [
        ["wonder", "--at", "broke.crs:1:9"],
        ["wonder", "--classes", "broke.crs"],
    ] {
        let asked = curios(&root, &question, "");
        let narrated = String::from_utf8_lossy(&asked.stderr);
        assert!(
            asked.status.success(),
            "{question:?} is answered: {narrated}"
        );
        assert!(
            narrated.starts_with(
                "Checking `broke.crs` · tests\nChecked `broke.crs` · tests: refused in "
            ),
            "{question:?}: {narrated}"
        );
    }
    let answered = stdout(&curios(&root, &["wonder", "--at", "broke.crs:1:9"], ""));
    assert!(answered.starts_with("/fine\n"), "{answered}");

    let clean = curios(&root, &["wonder", "--at", "clean.crs:1:9"], "");
    let narrated = String::from_utf8_lossy(&clean.stderr);
    assert!(
        narrated.starts_with("Checking `clean.crs` · tests\nChecked `clean.crs` · tests in "),
        "{narrated}"
    );
}
