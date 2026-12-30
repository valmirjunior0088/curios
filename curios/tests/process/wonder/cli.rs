//! `curios wonder` at the command line: a question answered on standard output, a place or a path asked of a checked unit, and the exit code each outcome takes.

use {
    super::test_support::*,
    crate::standard_library,
    curios::CABINET,
    curios_common::fill,
    std::{
        fs,
        io::Write,
        process::{Command, Stdio},
    },
};

/// A program of a kept structure, a sealed concept whose method is noted, a family and a concept whose representations are public, a definition not shown to end, a proof, and a witness the compiler writes.
const FACTS: &str = "use /std/{Nat, Eq}

--- A shade, kept.
struct Shade: Type {
    depth: Nat,
}

--- A size.
concept Sized(T: Type): Type {
    --- How big.
    size(T) -> Nat,
}

induct Tone: pub Type
| high()
| low()
end

concept Named(T: Type): pub Type {
    name(T) -> Nat,
}

--- Never returns.
def spin(n: Nat) -> Nat =>
    spin(n);

--- One is one.
def one_is_one: Eq()(1, 1) =
    Eq/refl();

struct Dot: pub Type {
    x: Nat,
}

satisfy /std/Spell(Dot) { .. }

--- A pair of sizes.
def Sizes: Type =
    { low: Nat, high: Nat };

/std/print(\"\")
";

/// An answer is written for whoever reads it, so a reader that leaves early — `curios wonder --stage wasm | head` — ends the command as a filter ends, with the code a broken pipe gives and nothing said: a panic over the pipe says what no answer does.
#[test]
fn a_reader_that_leaves_early_ends_the_question_with_nothing_said() {
    let root = temporary("reader-gone");
    fs::create_dir_all(&root).unwrap();
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(&root)
        .args(["wonder", "--stage", "wasm", "-"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("run the compiler");
    // Gone before the program is so much as read, so the rung's first line already has no reader.
    drop(child.stdout.take());
    child
        .stdin
        .take()
        .unwrap()
        .write_all(b"/std/print(\"\")\n")
        .unwrap();

    let ended = child.wait_with_output().expect("the compiler exits");
    let said = String::from_utf8_lossy(&ended.stderr);
    assert_eq!(ended.status.code(), Some(141), "{said}");
    assert!(!said.contains("panicked"), "{said}");
}

/// A goal on standard input is reported: located, rendered as `run` reports it, on stdout, and the incomplete state, exit 2.
#[test]
fn a_goal_is_reported_on_stdout_with_exit_two() {
    let root = temporary("stdin");
    fs::create_dir_all(&root).unwrap();

    let answered = curios(
        &root,
        &["check", "-"],
        "def _m : /std/Nat = ?;\n/std/print(\"\")\n",
    );

    assert_eq!(
        answered.status.code(),
        Some(2),
        "{}",
        String::from_utf8_lossy(&answered.stderr)
    );
    let text = stdout(&answered);
    assert!(text.contains("└─ [goal] <stdin>:1:21"), "{text}");
    // The check is narrated beside the answer, closed by what stopped it.
    let narrated = String::from_utf8_lossy(&answered.stderr);
    assert!(
        narrated.starts_with("Checking `<stdin>`\nChecked `<stdin>`: 1 goal in "),
        "{narrated}"
    );
}

/// A text's layout is the formatter's question, never the check's: a text that compiles clean answers nothing however it is laid out, read from standard input or from a package's files.
#[test]
fn the_check_says_nothing_of_a_texts_layout() {
    let root = project("layout");
    write(&root, "lib.crs", "pub   mod util\n");
    write(&root, "app.crs", "/std/print(  /app/util/word)\n");

    let entire = curios(&root, &["check"], "");
    assert!(entire.status.success());
    assert_eq!(stdout(&entire), "");

    let read = curios(&root, &["check", "-"], "/std/print(  \"\")\n");
    assert!(read.status.success());
    assert_eq!(stdout(&read), "");
}

/// `--manifest` takes the file as it is spelled, and a bare `curios.toml` names the one in the working directory: its parent is the empty path, which is no directory to resolve on its own.
#[test]
fn a_bare_manifest_override_names_the_working_directory() {
    let root = project("manifest-override");

    let answered = curios(&root, &["check", "--manifest", "curios.toml"], "");

    assert!(
        answered.status.success(),
        "{}",
        String::from_utf8_lossy(&answered.stderr)
    );
    assert!(stdout(&answered).is_empty(), "{}", stdout(&answered));
}

/// A place answers the name written there on stdout as `--name` answers a declaration, a block — its path, what it is declared as, the type and totality the library's check established of it, and where its name is written — then the prose and head its author wrote; and a segment of the path, the module it reaches.
#[test]
fn a_place_answers_the_name_written_there() {
    let root = project("at");
    write(
        &root,
        "util.crs",
        "--- The word a run prints.\npub def word : /std/Str = \"placed\";\n",
    );

    let answered = curios(&root, &["wonder", "--at", "app.crs:1:22"], "");

    assert!(
        answered.status.success(),
        "{}",
        String::from_utf8_lossy(&answered.stderr)
    );
    let answer = stdout(&answered);
    assert_eq!(
        answer,
        concat!(
            "/app/util/word\n",
            "│  total\n",
            "├─ --- The word a run prints.\n",
            "│  pub def word: /std/Str\n",
            "└─ [declaration] util.crs:2:9\n",
        )
    );

    // Asked again, of the library the first question filed: a unit restored from the cabinet states its declarations as one compiled now does.
    let again = curios(&root, &["wonder", "--at", "app.crs:1:22"], "");
    assert_eq!(stdout(&again), answer);

    // A segment of the path answers the module it reaches, closed where the library's `mod` line declares it, with the command that lists what it exposes.
    let module = curios(&root, &["wonder", "--at", "app.crs:1:18"], "");
    assert_eq!(
        stdout(&module),
        concat!(
            "/app/util\n",
            "│  module\n",
            "├─ try; curios wonder --name /app/util app.crs\n",
            "└─ [module] lib.crs:1:9\n",
        )
    );
}

/// A place at a structure's field answers the field within its structure, where it is written and where it is read alike: the structure's head, the field's prose above it and its closing word, its siblings left out, and its type said beside where it is read.
#[test]
fn a_place_answers_a_field_within_its_structure() {
    let root = project("at-field");
    write(
        &root,
        "app.crs",
        "use /std/{Nat}\n\nstruct Point: pub Type {\n    --- How far along.\n    along: Nat,\n    up: Nat,\n}\n\ndef read(held: Point) -> Nat =>\n    held.along;\n\n/std/print(\"\")\n",
    );

    for (place, type_) in [("app.crs:5:5", ""), ("app.crs:10:10", "│  type: `Nat`\n")] {
        let answered = curios(&root, &["wonder", "--at", place], "");

        assert!(
            answered.status.success(),
            "{}",
            String::from_utf8_lossy(&answered.stderr)
        );
        assert_eq!(
            stdout(&answered),
            [
                "along\n",
                "│  field of `/Point`\n",
                type_,
                "├─ struct Point: pub Type {\n",
                "│      --- How far along.\n",
                "│      along: Nat,\n",
                "│  }\n",
                "└─ [field] app.crs:5:5\n",
            ]
            .concat(),
            "{place}"
        );
    }
}

/// A place in a program answers alike however often it is asked: the first question files the program's declarations, and the ones after it are answered over what was filed.
#[test]
fn a_place_in_a_program_answers_alike_asked_again() {
    let root = project("at-again");
    write(
        &root,
        "app.crs",
        "use /std/{Nat}\n\ndef twice(n: Nat) -> Nat =>\n    n + n;\n\n/std/print(\"\")\n",
    );

    for asked in ["first", "again"] {
        let answered = curios(&root, &["wonder", "--at", "app.crs:4:5"], "");

        assert!(
            answered.status.success(),
            "{}",
            String::from_utf8_lossy(&answered.stderr)
        );
        assert_eq!(
            stdout(&answered),
            concat!(
                "n\n",
                "│  local\n",
                "│  type: `Nat`\n",
                "│\n",
                "│  3 │ def twice(n: Nat) -> Nat =>\n",
                "│    │           ^\n",
                "│\n",
                "└─ [local] app.crs:3:11\n",
            ),
            "{asked}"
        );
    }
}

/// A place in a library's file answers what is written there whatever the cabinet holds of the library: here the check of the package entire files the library, beside an executable, before the place is asked.
#[test]
fn a_place_answers_over_a_library_a_check_filed() {
    let root = project("at-filed");
    let checked = curios(&root, &["check"], "");
    assert!(
        checked.status.success(),
        "{}",
        String::from_utf8_lossy(&checked.stderr)
    );

    let answered = curios(&root, &["wonder", "--at", "util.crs:1:9"], "");

    assert!(
        answered.status.success(),
        "{}",
        String::from_utf8_lossy(&answered.stderr)
    );
    let answer = stdout(&answered);
    assert!(answer.starts_with("/app/util/word\n"), "{answer:?}");
}

/// A place in a file of the standard library's package answers what is written there: the package is lowered over the library the compiler carries, and what it keeps of that library's files lies in the files the package holds. Asked of a copy, so the tree's own package keeps no cabinet.
#[test]
fn a_place_in_the_standard_librarys_package_answers() {
    let root = temporary("at-std");
    standard_library(&root);
    let text = fs::read_to_string(root.join("Bool.crs")).unwrap();
    let line = 1 + text
        .lines()
        .position(|line| line.starts_with("pub def not("))
        .expect("the library declares `not`");

    let answered = curios(
        &root,
        &["wonder", "--at", &format!("Bool.crs:{line}:9")],
        "",
    );

    assert!(
        answered.status.success(),
        "{}",
        String::from_utf8_lossy(&answered.stderr)
    );
    let answer = stdout(&answered);
    assert!(answer.starts_with("/std/Bool/not\n"), "{answer:?}");
}

/// The place a refusal closes on is asked of `--at` as it was printed, from where it was printed: here a nested module's file, its path spelled from the package's root.
#[test]
fn a_refusals_place_is_asked_as_it_was_printed() {
    let root = temporary("pasted");
    write(
        &root,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    write(&root, "lib.crs", "pub mod a\n");
    write(&root, "a.crs", "pub mod b\n");
    write(
        &root,
        "a/b.crs",
        "use /std/{Nat, Str}\n\npub def count: Nat = 1;\n\npub def shown: Str = count;\n",
    );

    let checked = stdout(&curios(&root, &["check"], ""));
    let place = checked
        .lines()
        .find_map(|line| line.strip_prefix("└─ [error] "))
        .unwrap_or_else(|| panic!("a refusal closes on its place: {checked}"));
    assert_eq!(place, "a/b.crs:5:22");

    let answered = curios(&root, &["wonder", "--at", place], "");

    assert!(
        answered.status.success(),
        "{}",
        String::from_utf8_lossy(&answered.stderr)
    );
    let answer = stdout(&answered);
    assert!(answer.starts_with("/app/a/b/count\n"), "{answer:?}");
}

/// A block about a type with witnesses in scope points to the view that lists them, asked of the subject the block was asked of: through `--name`, and through `--at` of its place's file.
#[test]
fn a_block_points_to_the_view_listing_its_witnesses() {
    let root = project("pointer");

    let named = stdout(&curios(
        &root,
        &["wonder", "--name", "/std/Show", "app.crs"],
        "",
    ));
    assert!(
        named.contains("├─ try; curios wonder --name /std/Show --witnesses app.crs\n"),
        "{named}"
    );

    let placed = stdout(&curios(&root, &["wonder", "--at", "util.crs:1:20"], ""));
    assert!(placed.contains(" --witnesses util.crs\n"), "{placed}");

    let listed = stdout(&curios(
        &root,
        &["wonder", "--name", "/std/Show", "--witnesses", "app.crs"],
        "",
    ));
    // Each witness is an entry on the block: its name, which `--name` takes, its head as its author wrote it, closed by where it is written, or by the module that declares it where no file holds it.
    assert!(
        listed.contains(
            "\n├─ /std/Bool/witness~/std/Show/Show(Bool): satisfy Show(Bool); /std/Bool\n"
        ),
        "{listed}"
    );
    assert!(!listed.contains('\t'), "{listed}");
    assert!(
        listed
            .trim_end()
            .ends_with("└─ [declaration] /std/Show/Show"),
        "{listed}"
    );
}

/// The name each witness a listing holds leads its entry with is the one `--name` answers it by, whatever its key's heads are: a family's, an intrinsic type's, a tuple type's shape, and a concept of several arguments'.
#[test]
fn every_listed_witness_is_answered_by_the_name_it_leads_with() {
    let root = temporary("witness-names");
    fs::create_dir_all(&root).unwrap();

    for concept in ["/std/ops/Ord", "/std/ops/Monad/Lift"] {
        let listed = stdout(&curios(
            &root,
            &["wonder", "--name", concept, "--witnesses"],
            "",
        ));
        let entries = listed
            .lines()
            .filter_map(|line| line.strip_prefix("├─ "))
            .filter_map(|entry| entry.split_once(": satisfy"))
            .collect::<Vec<_>>();
        assert!(entries.len() > 2, "{listed}");

        for (name, head) in entries {
            // An entry closes on where its witness is written, past its head; the block's entry is its source, its prose above its head.
            let head = head.split_once("; ").map_or(head, |(head, _)| head);
            let answered = curios(&root, &["wonder", "--name", name], "");
            let block = stdout(&answered);
            assert_eq!(answered.status.code(), Some(0), "{name}: {block}");
            assert!(block.contains(&format!("satisfy{head}")), "{name}: {block}");
            // No file holds the standard library's text, so its block closes on the name it was asked by.
            assert!(
                block
                    .trim_end()
                    .ends_with(&format!("└─ [declaration] {name}")),
                "{name}: {block}"
            );
        }
    }
}

/// A program deriving a witness, and the name its listing leads it with.
const DERIVED: &str = "struct Dot: pub Type {\n    x: /std/Nat,\n}\n\nsatisfy /std/Spell(Dot) { .. }\n\n/std/print(\"\")\n";

/// The name a witness of [`DERIVED`] is listed under.
const DERIVED_NAME: &str = "/witness~/std/Spell/Spell(/Dot)";

/// A witness asked by its name is answered by what it witnesses as its author wrote it, its source the head alone, and a derived one at `core-elab` by the body its derivation wrote, which its source does not hold.
#[test]
fn a_derived_witness_is_answered_with_its_body_at_core_elab() {
    let root = temporary("derived-witness");
    fs::create_dir_all(&root).unwrap();

    let listed = stdout(&curios(
        &root,
        &["wonder", "--name", "/std/Spell", "--witnesses", "-"],
        DERIVED,
    ));
    assert!(
        listed.contains(&format!(
            "├─ {DERIVED_NAME}: satisfy /std/Spell(Dot); <stdin>:5:9\n"
        )),
        "{listed}"
    );

    let named = stdout(&curios(
        &root,
        &["wonder", "--name", DERIVED_NAME, "-"],
        DERIVED,
    ));
    assert_eq!(
        named,
        "/std/Spell(Dot)\n│  derived\n├─ satisfy /std/Spell(Dot)\n└─ [declaration] <stdin>:5:9\n"
    );

    let staged = stdout(&curios(
        &root,
        &[
            "wonder",
            "--name",
            DERIVED_NAME,
            "--stage",
            "core-elab",
            "-",
        ],
        DERIVED,
    ));
    let (_, part) = staged
        .split_once("\n\n")
        .expect("a blank line parts the block from the part");
    assert!(part.contains(&format!("def {DERIVED_NAME}:")), "{part}");
    assert!(part.contains("/std/Spell/record("), "{part}");
}

/// A program writing a witness's body out.
const AUTHORED: &str = "struct Dot: pub Type {\n    x: /std/Nat,\n}\n\nsatisfy /std/Show(Dot) {\n    show(_) => \"dot\",\n}\n\n/std/print(\"\")\n";

/// A witness whose body its author writes says so, as one the compiler writes says that: its answer shows the head alone, so who wrote the body is one word either way.
#[test]
fn a_written_witness_says_its_author_wrote_its_body() {
    let root = temporary("authored-witness");
    fs::create_dir_all(&root).unwrap();

    let named = stdout(&curios(
        &root,
        &["wonder", "--name", "/witness~/std/Show/Show(/Dot)", "-"],
        AUTHORED,
    ));
    assert_eq!(
        named,
        "/std/Show(Dot)\n│  authored\n├─ satisfy /std/Show(Dot)\n└─ [declaration] <stdin>:5:9\n"
    );
}

/// A witness has no name a program writes, so the word that opens it is where a place answers it, as `--name` answers it; and the word stays the keyword it is.
#[test]
fn a_witness_is_answered_at_the_word_that_opens_it() {
    let root = temporary("witness-word");
    fs::create_dir_all(&root).unwrap();
    write(&root, "derived.crs", DERIVED);

    for column in [1, 7] {
        let place = format!("derived.crs:5:{column}");
        assert_eq!(
            stdout(&curios(&root, &["wonder", "--at", &place], "")),
            "/std/Spell(Dot)\n│  derived\n├─ satisfy /std/Spell(Dot)\n└─ [declaration] derived.crs:5:9\n",
            "{place}"
        );
    }
    let classes = stdout(&curios(&root, &["wonder", "--classes", "derived.crs"], ""));
    assert!(
        classes.contains("derived.crs:5:1\t7\tkeyword\t-\n"),
        "{classes}"
    );
}

/// A witness's name no witness in scope is declared under is refused by kind, pointing to the listing of its concept's witnesses; and a witness, which has no path, is refused at every view that finds a part of the program by one.
#[test]
fn a_witness_is_refused_where_nothing_answers_its_name() {
    let root = temporary("refused-witness");
    fs::create_dir_all(&root).unwrap();
    let refused = |arguments: &[&str]| {
        let output = curios(&root, arguments, DERIVED);
        assert_eq!(output.status.code(), Some(1), "{arguments:?}");

        String::from_utf8_lossy(&output.stderr).into_owned()
    };

    assert_eq!(
        refused(&["wonder", "--name", "/witness~/std/Spell/Spell(/Nope)", "-"]),
        "unknown witness\n│  no witness in scope is declared under this name\n│  `--name /std/Spell/Spell --witnesses` lists those that are\n└─ [error] /witness~/std/Spell/Spell(/Nope)\n"
    );
    for view in [&["--stage", "anf"][..], &["--footprint"][..]] {
        let mut arguments = vec!["wonder", "--name", DERIVED_NAME];
        arguments.extend_from_slice(view);
        arguments.push("-");
        let said = refused(&arguments);
        assert!(said.starts_with("no path\n"), "{said}");
        assert!(
            said.contains("│  a witness's rungs end at `core-elab`\n"),
            "{said}"
        );
    }
}

/// A module is answered by a block: whether its `mod` line is written `pub`, how many names and modules it exposes, an entry behind a `├─` for each thing it exposes, and its `mod` line's place as the close. One no documentation page shows, a private one, is answered as one a page shows is, with nothing it keeps.
#[test]
fn a_module_is_answered_by_a_block_whether_or_not_a_page_shows_it() {
    let root = project("exports");
    write(&root, "lib.crs", "pub mod util\nmod kept\n");
    write(
        &root,
        "kept.crs",
        "pub def word: /std/Str =\n    \"kept\";\ndef hidden: /std/Str =\n    \"\";\npub mod deeper\n",
    );
    write(
        &root,
        "kept/deeper.crs",
        "pub def one: /std/Nat =\n    1;\n",
    );

    let shown = curios(&root, &["wonder", "--name", "/app/util", "app.crs"], "");
    assert!(
        shown.status.success(),
        "{}",
        String::from_utf8_lossy(&shown.stderr)
    );
    assert_eq!(
        stdout(&shown),
        concat!(
            "/app/util\n",
            "│  public module, exposing 1 name\n",
            "├─ pub def word: /std/Str\n",
            "└─ [module] lib.crs:1:9\n",
        )
    );

    let kept = curios(&root, &["wonder", "--name", "/app/kept", "app.crs"], "");
    assert!(
        kept.status.success(),
        "{}",
        String::from_utf8_lossy(&kept.stderr)
    );
    assert_eq!(
        stdout(&kept),
        concat!(
            "/app/kept\n",
            "│  private module, exposing 1 name and 1 module\n",
            "├─ pub def word: /std/Str\n",
            "├─ pub mod deeper, exposing 1 name\n",
            "└─ [module] lib.crs:2:5\n",
        )
    );
}

/// A module no documentation page shows is read off the lowering, so it answers where its library does not check, and a module a page shows is refused there as a build is.
#[test]
fn a_private_module_answers_where_its_library_does_not_check() {
    let root = project("exports-unchecked");
    write(&root, "lib.crs", "pub mod util\nmod kept\n");
    write(&root, "util.crs", "pub def word: /std/Str =\n    true;\n");
    write(
        &root,
        "kept.crs",
        "pub def word: /std/Str =\n    \"kept\";\n",
    );

    let kept = curios(&root, &["wonder", "--name", "/app/kept", "app.crs"], "");
    assert!(
        kept.status.success(),
        "{}",
        String::from_utf8_lossy(&kept.stderr)
    );
    assert_eq!(
        stdout(&kept),
        concat!(
            "/app/kept\n",
            "│  private module, exposing 1 name\n",
            "├─ pub def word: /std/Str\n",
            "└─ [module] lib.crs:2:5\n",
        )
    );

    let shown = curios(&root, &["wonder", "--name", "/app/util", "app.crs"], "");
    let refused = String::from_utf8_lossy(&shown.stderr);
    assert!(!shown.status.success());
    assert!(refused.contains("[error] util.crs:2:5"), "{refused}");
}

/// `--name` answers everything a path names: a module by its block, and a facade's path, which names a declaration and a module, by the declaration and then the module, a blank line between.
#[test]
fn a_path_naming_a_module_answers_the_module_beside_its_declaration() {
    let root = project("named-module");
    write(
        &root,
        "lib.crs",
        "pub mod util\npub mod word\npub use word/{def word}\n",
    );
    write(
        &root,
        "word.crs",
        "pub def word: /std/Str =\n    \"w\";\npub def other: /std/Str =\n    \"o\";\n",
    );

    let module = curios(&root, &["wonder", "--name", "/app/util", "app.crs"], "");
    assert!(
        module.status.success(),
        "{}",
        String::from_utf8_lossy(&module.stderr)
    );
    assert_eq!(
        stdout(&module),
        concat!(
            "/app/util\n",
            "│  public module, exposing 1 name\n",
            "├─ pub def word: /std/Str\n",
            "└─ [module] lib.crs:1:9\n",
        )
    );

    let facade = curios(&root, &["wonder", "--name", "/app/word", "app.crs"], "");
    assert!(
        facade.status.success(),
        "{}",
        String::from_utf8_lossy(&facade.stderr)
    );
    assert_eq!(
        stdout(&facade),
        concat!(
            "/app/word\n",
            "│  total\n",
            "│  declared at `/app/word/word`\n",
            "├─ pub def word: /std/Str\n",
            "└─ [declaration] word.crs:1:9\n",
            "\n",
            "/app/word\n",
            "│  public module, exposing 1 more name\n",
            "├─ pub def other: /std/Str\n",
            "└─ [module] lib.crs:2:9\n",
        )
    );
}

/// A declaration's block states what its source does not show, in the words its documentation page says the same facts in — how its representation stands and whether it is proven total — and holds its source as one entry: its prose above its head, its members with it, each beneath its own prose, where its representation is public and its head alone where it is kept, as its page shows it, and its body left out. What the source line shows, its keyword and its own `pub`, is no fact, and neither is a type the head states.
#[test]
fn a_block_states_what_a_source_does_not_show_and_holds_the_source() {
    let root = temporary("named-facts");
    write(&root, "facts.crs", FACTS);
    let named = |path: &str| {
        let answered = curios(&root, &["wonder", "--name", path, "facts.crs"], "");
        assert!(
            answered.status.success(),
            "{}",
            String::from_utf8_lossy(&answered.stderr)
        );

        stdout(&answered)
    };

    assert_eq!(
        named("/Shade"),
        concat!(
            "/Shade\n",
            "│  opaque\n",
            "├─ --- A shade, kept.\n",
            "│  struct Shade: Type\n",
            "└─ [declaration] facts.crs:4:8\n",
        )
    );
    assert_eq!(
        named("/Sized"),
        concat!(
            "/Sized\n",
            "│  sealed\n",
            "├─ --- A size.\n",
            "│  concept Sized(T: Type): Type {\n",
            "│      --- How big.\n",
            "│      size(T) -> Nat,\n",
            "│  }\n",
            "└─ [declaration] facts.crs:9:9\n",
        )
    );
    assert_eq!(
        named("/Tone"),
        concat!(
            "/Tone\n",
            "│  transparent\n",
            "├─ induct Tone: pub Type\n",
            "│  | high()\n",
            "│  | low()\n",
            "│  end\n",
            "└─ [declaration] facts.crs:14:8\n",
        )
    );
    assert!(named("/Named").starts_with("/Named\n│  unsealed\n"));
    assert_eq!(
        named("/spin"),
        concat!(
            "/spin\n",
            "│  unfounded\n",
            "├─ --- Never returns.\n",
            "│  def spin(n: Nat) -> Nat\n",
            "└─ [declaration] facts.crs:24:5\n",
        )
    );
    assert_eq!(
        named("/one_is_one"),
        concat!(
            "/one_is_one\n",
            "├─ --- One is one.\n",
            "│  def one_is_one: Eq()(1, 1)\n",
            "└─ [declaration] facts.crs:28:5\n",
        )
    );
    // A type its author wrote states whether it is shown to end, as a function does: one that loops may be named, and no checker computes it.
    assert_eq!(
        named("/Sizes"),
        concat!(
            "/Sizes\n",
            "│  total\n",
            "├─ --- A pair of sizes.\n",
            "│  def Sizes: Type\n",
            "└─ [declaration] facts.crs:38:5\n",
        )
    );
    // A member is answered within its owner's head and closing word, its own prose above its own line and its siblings left out.
    assert_eq!(
        named("/Sized/size"),
        concat!(
            "/Sized/size\n",
            "├─ concept Sized(T: Type): Type {\n",
            "│      --- How big.\n",
            "│      size(T) -> Nat,\n",
            "│  }\n",
            "└─ [declaration] facts.crs:11:5\n",
        )
    );
    assert_eq!(
        named("/Tone/low"),
        concat!(
            "/Tone/low\n",
            "├─ induct Tone: pub Type\n",
            "│  | low()\n",
            "│  end\n",
            "└─ [declaration] facts.crs:16:3\n",
        )
    );

    // A place answers the name written there by the same block: a proof of the file's own, once the file checks, and a witness, which has no path and is answered by its head, the compiler writing its body.
    let at = |place: &str| stdout(&curios(&root, &["wonder", "--at", place], ""));
    assert_eq!(at("facts.crs:28:5"), named("/one_is_one"));
    assert_eq!(at("facts.crs:38:5"), named("/Sizes"));
    assert_eq!(
        at("facts.crs:35:24"),
        concat!(
            "/std/Spell(Dot)\n",
            "│  derived\n",
            "├─ satisfy /std/Spell(Dot)\n",
            "└─ [declaration] facts.crs:35:9\n",
        )
    );
}

/// What the compiler provides is answered as any other declaration: by the word that says the compiler provides it, by its source as the library's documentation holds it, and on the path asked, since no reader writes the root that declares it. A facade's module then lists what it exposes beside that declaration.
#[test]
fn what_the_compiler_provides_is_answered_on_the_path_asked() {
    let root = temporary("named-intrinsic");
    fs::create_dir_all(&root).unwrap();
    let named = |path: &str| stdout(&curios(&root, &["wonder", "--name", path], ""));

    let list = named("/std/List");
    assert!(
        list.starts_with("/std/List\n│  intrinsic\n│  witnesses: "),
        "{list}"
    );
    assert!(
        list.contains(concat!(
            "│  pub def List(T: Sort) -> Type\n",
            "├─ try; curios wonder --name /std/List --witnesses\n",
            "└─ [declaration] /std/List\n",
            "\n",
            "/std/List\n",
            "│  public module, exposing ",
        )),
        "the module lists what it exposes beside the declaration: {list}"
    );
    assert!(!list.contains("/sys"), "{list}");

    // What the compiler provides states no totality, a function no more than a type: no author wrote a body that could be partial.
    let add = named("/std/Nat/add");
    assert!(
        add.starts_with(concat!(
            "/std/Nat/add\n",
            "│  intrinsic\n",
            "├─ --- Their sum.\n",
            "│  pub def add(a: Nat, b: Nat) -> Nat\n",
            "└─ [declaration] /std/Nat/add\n",
            "\n",
            "/std/Nat/add\n",
            "│  public module",
        )),
        "{add}"
    );

    // A family the library declares is its author's, whatever the compiler builds of it: answered at the module that declares it, and so is each of its constructors.
    let option = named("/std/Option");
    assert!(
        option.starts_with("/std/Option\n│  transparent\n│  witnesses: "),
        "{option}"
    );
    assert!(
        option.contains(concat!(
            "│  pub induct Option(A: Sort): pub Type\n",
            "│  --- There is none.\n",
            "│  | none()\n",
            "│  --- The value is there.\n",
            "│  | some(A)\n",
            "│  end\n",
            "├─ try; curios wonder --name /std/Option --witnesses\n",
            "└─ [declaration] /std/Option/Option\n",
            "\n",
            "/std/Option\n",
        )),
        "{option}"
    );
    assert!(
        option.contains("more names\n├─ pub use Option/{none, some}\n"),
        "the module lists what it exposes beside the declaration: {option}"
    );
    assert_eq!(
        named("/std/Option/some"),
        concat!(
            "/std/Option/some\n",
            "├─ pub induct Option(A: Sort): pub Type\n",
            "│  --- The value is there.\n",
            "│  | some(A)\n",
            "│  end\n",
            "└─ [declaration] /std/Option/Option/some\n",
        )
    );

    // A type the library's author wrote states its totality, as a function does, and nothing more: one that ends in `Prop` says on its line that it is a proposition.
    let valid = named("/std/Char/Valid");
    assert!(
        valid
            .starts_with("/std/Char/Valid\n│  total\n├─ --- That `code` is a Unicode scalar value"),
        "{valid}"
    );

    // A place that names what the compiler provides answers the same: its source off the library's documentation, on the path a reader writes.
    let placed = stdout(&curios(
        &root,
        &["wonder", "--at", "<stdin>:1:13"],
        "def n: /std/Nat = 1;\n/std/print(\"\")\n",
    ));
    assert!(
        placed.starts_with("/std/Nat\n│  intrinsic\n│  witnesses: "),
        "{placed}"
    );
    assert!(
        placed.contains("│  pub def Nat: Type\n├─ try; curios wonder --name /std/Nat --witnesses -\n└─ [declaration] /std/Nat\n"),
        "{placed}"
    );

    // A place that mentions such a type answers the same, off the unit in scope that declares it.
    let mentioned = stdout(&curios(
        &root,
        &["wonder", "--at", "<stdin>:1:39"],
        "def kept(code: /std/Nat, p: /std/Char/Valid(code)) -> /std/Char/Valid(code) => p;\n/std/print(\"\")\n",
    ));
    assert!(
        mentioned
            .starts_with("/std/Char/Valid\n│  total\n├─ --- That `code` is a Unicode scalar value"),
        "{mentioned}"
    );
}

/// A block says the path a declaration is declared at where its last line does not: a declaration of a library read from no file closes on that path, and one a file holds on its place, the path above it.
#[test]
fn a_block_says_where_a_declaration_is_declared_once() {
    let root = temporary("named-declared-at");
    fs::create_dir_all(&root).unwrap();

    let show = stdout(&curios(&root, &["wonder", "--name", "/std/Show"], ""));
    assert!(
        show.starts_with("/std/Show\n│  unsealed\n│  witnesses: "),
        "{show}"
    );
    assert!(!show.contains("declared at"), "{show}");
    assert!(
        show.contains("\n└─ [declaration] /std/Show/Show\n"),
        "{show}"
    );

    // A proof of a dependency states no totality at the use site, nothing running one.
    let proof = stdout(&curios(
        &root,
        &["wonder", "--at", "<stdin>:1:28"],
        "let q = /std/Option/some_inj;\n/std/print(\"\")\n",
    ));
    assert!(
        proof.starts_with("/std/Option/some_inj\n├─ --- "),
        "{proof}"
    );
}

/// `--classes` lists a row a span, four fields joined by tabs in every row — its place, its length, its class and its modifiers — and `-` where a span has no modifier, so a script splits every row alike.
#[test]
fn the_classes_are_rows_of_four_fields_joined_by_tabs() {
    let root = project("classes-rows");

    let classed = curios(&root, &["wonder", "--classes", "app.crs"], "");
    assert!(
        classed.status.success(),
        "{}",
        String::from_utf8_lossy(&classed.stderr)
    );
    assert_eq!(
        stdout(&classed),
        concat!(
            "app.crs:1:2\t3\tmodule\tdefault-library\n",
            "app.crs:1:6\t5\tfunction\tdefault-library\n",
            "app.crs:1:13\t3\tmodule\t-\n",
            "app.crs:1:17\t4\tmodule\t-\n",
            "app.crs:1:22\t4\tvalue\t-\n",
        )
    );
}

/// A place where nothing is named is refused, as a path that names nothing is: no answer is written, and the refusal says why.
#[test]
fn a_place_naming_nothing_is_refused() {
    let root = project("nothing-named");

    // The `pub` a declaration opens with names nothing.
    let nothing = curios(&root, &["wonder", "--at", "util.crs:1:1"], "");
    let said = String::from_utf8_lossy(&nothing.stderr);
    assert_eq!(nothing.status.code(), Some(1), "{said}");
    assert_eq!(stdout(&nothing), "");
    assert!(
        said.contains("nothing here\n│  no name or term stands at this place"),
        "{said}"
    );
}

/// A path that names nothing is refused as a program that wrote it is told: the step that failed, and the nearest name a reader may write there.
#[test]
fn a_path_naming_nothing_offers_the_nearest_name() {
    let root = temporary("nearest-named");
    fs::create_dir_all(&root).unwrap();

    let refused = curios(&root, &["wonder", "--name", "/std/Nat/ad"], "");
    let said = String::from_utf8_lossy(&refused.stderr);
    assert_eq!(refused.status.code(), Some(1), "{said}");
    assert!(
        said.contains("has no `ad`") && said.contains("did you mean `add`?"),
        "{said}"
    );
}

/// A written name is resolved where it is lowered, so a program whose first declaration is a type mismatch still answers where a name is declared.
#[test]
fn a_program_that_does_not_check_answers_where_a_name_is_declared() {
    let root = temporary("at-refused");
    fs::create_dir_all(&root).unwrap();

    let answered = curios(
        &root,
        &["wonder", "--at", "<stdin>:2:21"],
        "def one: /std/Nat = true;\ndef two: /std/Nat = one;\n/std/print(\"\")\n",
    );

    assert!(
        answered.status.success(),
        "{}",
        String::from_utf8_lossy(&answered.stderr)
    );
    assert_eq!(
        stdout(&answered),
        concat!(
            "/one\n",
            "├─ def one: /std/Nat\n",
            "└─ [declaration] <stdin>:1:5\n",
        )
    );
}

/// A stage that the program does not reach is not an answer: diagnostics on stderr, exit 1, stdout empty.
#[test]
fn an_unreached_stage_leaves_stdout_empty() {
    let root = temporary("unreached");
    fs::create_dir_all(&root).unwrap();

    let refused = curios(
        &root,
        &["wonder", "--stage", "wasm", "-"],
        "def m : /std/Nat = true;\n/std/print(\"\")\n",
    );

    assert_eq!(refused.status.code(), Some(1));
    assert!(refused.stdout.is_empty());
    assert!(String::from_utf8_lossy(&refused.stderr).contains("type mismatch"));
}

/// A question stopped before it could answer exits as a build would, so written goals alone are the incomplete state that exits 2 — for `--stage`, `--footprint` and `--tests` alike — and so does `check`, which reports them.
#[test]
fn a_question_stopped_by_goals_alone_exits_two() {
    let root = temporary("goals");
    fs::create_dir_all(&root).unwrap();
    let program = "def _n : /std/Nat = ?;\n/std/print(\"\")\n";

    for query in [
        &["wonder", "--stage", "wasm", "-"][..],
        &["wonder", "--name", "/_n", "--footprint", "-"],
        &["wonder", "--tests", "-"],
    ] {
        let stopped = curios(&root, query, program);
        assert_eq!(
            stopped.status.code(),
            Some(2),
            "{}: {}",
            query.join(" "),
            String::from_utf8_lossy(&stopped.stderr)
        );
        assert!(stopped.stdout.is_empty(), "{}", query.join(" "));
    }

    let answered = curios(&root, &["check", "-"], program);
    assert_eq!(answered.status.code(), Some(2));
}

/// A check of a package compiles its library twice where an executable stands on it, with its tests, which the check reads, and as the executable is built over it: the transcript says which the first is, so the two compiles of one unit are told apart.
#[test]
fn a_library_checked_with_its_tests_is_narrated_as_that() {
    let root = project("tested-narrated");

    let checked = curios(&root, &["check"], "");

    let narrated = String::from_utf8_lossy(&checked.stderr);
    assert!(checked.status.success(), "{narrated}");
    // Each line up to what its step took, which no two runs share.
    let steps = narrated
        .lines()
        .map(|line| line.split(" in ").next().unwrap_or(line))
        .collect::<Vec<_>>();
    assert_eq!(
        steps,
        [
            "Checking `/app` · tests",
            "Checked `/app` · tests",
            "Storing `/app` · tests",
            "Stored `/app` · tests",
            "Checking `/app`",
            "Checked `/app`",
            "Storing `/app`",
            "Stored `/app`",
            "Checking `app`",
            "Checked `app`",
            "Storing `app`",
            "Stored `app`",
            "0 lints",
        ],
        "{narrated}"
    );
}

/// `--footprint` answers the block `--name` answers with, without the source it holds there, then, a blank line before, a row a function of five tab-separated fields: here the one row of a declaration the program never reaches.
#[test]
fn a_footprint_is_the_block_then_a_row_of_five_fields_a_function() {
    let root = temporary("footprint");
    fs::create_dir_all(&root).unwrap();
    let program = "def helper(x : /std/Nat) -> /std/Nat => x + 1;\n/std/print(\"hello\\n\")\n";

    let answered = curios(
        &root,
        &["wonder", "--name", "/helper", "--footprint", "-"],
        program,
    );
    assert_eq!(
        answered.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&answered.stderr)
    );
    let stdout = String::from_utf8_lossy(&answered.stdout);
    let (block, rows) = stdout
        .split_once("\n\n")
        .expect("a blank line parts the block from the rows");
    assert_eq!(
        block, "/helper\n│  total\n└─ [declaration] <stdin>:1:5",
        "{stdout}"
    );
    assert_eq!(rows, "/helper\tnot linked\t-\t-\t-\n");
}

/// Past the rows and a blank line, `--footprint` gives each write in place that was refused a line of the function, the construction and the value, and what refused it, once for a function and its heap twin, whose rows each count it. A tree read again after `bump` rebuilt it refuses the one write that a tree read no more allows, and then nothing stands past the rows.
#[test]
fn a_footprint_ends_with_a_line_for_each_write_in_place_that_was_refused() {
    let root = temporary("footprint-refused");
    fs::create_dir_all(&root).unwrap();
    let rows_past_the_block = |after: &str| {
        let program = fill!(
            "use /std/{Str, Nat, List, Option, Result, Io, Proc, Fmt}

induct Tree: Type | leaf(Nat) | node(Tree, Tree) end

def build(d: Nat, v: Nat) -> Tree =>
    match d | 0 => Tree/leaf(v) | e + 1 => Tree/node(build(e, v * 2), build(e, v + 1)) end;

def bump(t: Tree) -> Tree =>
    match t | leaf(a) => Tree/leaf(a + 1) | node(l, r) => Tree/node(bump(l), bump(r)) end;

def sum(t: Tree) -> Nat =>
    match t | leaf(a) => a | node(l, r) => sum(l) + 2 * sum(r) end;

def execute() -> Io/Try(Str, {}) =>
    let arguments = Proc/args()!;
    let t = build(List/length(arguments), 1);
    let () = Fmt/print(\"% %\\n\")(sum(bump(t)))(${after})!;
    Io/Try/pure(());

execute()
",
            after
        );
        let answered = curios(
            &root,
            &["wonder", "--name", "/bump", "--footprint", "-"],
            &program,
        );
        assert_eq!(
            answered.status.code(),
            Some(0),
            "{}",
            String::from_utf8_lossy(&answered.stderr)
        );
        let stdout = String::from_utf8_lossy(&answered.stdout).into_owned();
        let (_, rows) = stdout
            .split_once("\n\n")
            .expect("a blank line parts the block from the rows");
        rows.to_string()
    };
    let counts = |rows: &str| {
        rows.lines()
            .map(|row| {
                let fields = row.split('\t').collect::<Vec<_>>();
                let [_, fate, _, rebuilds, refused] = fields[..] else {
                    panic!("{row}");
                };
                format!("{fate} {rebuilds} {refused}")
            })
            .collect::<Vec<_>>()
    };

    let shared = rows_past_the_block("sum(t)");
    let (rows, refused) = shared
        .split_once("\n\n")
        .expect("a blank line parts the rows from the lines");
    assert_eq!(counts(rows), ["kept 0 1", "heap twin 0 1"], "{shared}");
    let fields = refused.trim_end().split('\t').collect::<Vec<_>>();
    let [function, write, because] = fields[..] else {
        panic!("{shared}");
    };
    assert_eq!(function, "/bump");
    let (_, into) = write
        .split_once(" into ")
        .expect("a construction into a value");
    assert!(into.ends_with("$t"), "{shared}");
    assert_eq!(because, format!("the function was only lent {into}"));

    let unread = rows_past_the_block("0");
    assert_eq!(counts(&unread), ["kept 1 0", "heap twin 1 0"], "{unread}");
}

/// `--stage` beside `--name` answers the block, without the source it holds for `--name` alone, then, a blank line before, the declaration's part of the rung, closed on a line of its own: at `text`, its text reprinted, and nothing of its neighbours.
#[test]
fn a_stage_beside_a_name_is_the_block_then_the_declarations_part() {
    let root = temporary("named-stage");
    fs::create_dir_all(&root).unwrap();
    let program = "def helper(x : /std/Nat) -> /std/Nat => x + 1;\n\ndef other(x : /std/Nat) -> /std/Nat => x;\n\n/std/print(\"hello\\n\")\n";

    let answered = curios(
        &root,
        &["wonder", "--name", "/helper", "--stage", "text", "-"],
        program,
    );
    assert_eq!(
        answered.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&answered.stderr)
    );
    let stdout = String::from_utf8_lossy(&answered.stdout);
    let (block, part) = stdout
        .split_once("\n\n")
        .expect("a blank line parts the block from the part");
    assert_eq!(
        block, "/helper\n│  total\n└─ [declaration] <stdin>:1:5",
        "{stdout}"
    );
    assert_eq!(part, "def helper(x: /std/Nat) -> /std/Nat =>\n    x + 1;\n");
}

/// A place's answer at a bare name a `use` line brought into scope states that line as it is written, an entry closed by where the line writes what brought the name, each name by its own line; an answer at a name the file declares, or at the line itself, states none.
#[test]
fn a_bare_name_is_answered_with_the_line_that_brought_it() {
    let root = temporary("named-brought");
    write(
        &root,
        "brought.crs",
        "use /std/{Nat}\nuse /std/{Bool, print}\n\npub def same(n: Nat) -> Bool =>\n    n == n;\n\npub def twice(n: Nat) -> Bool =>\n    same(n);\n\nprint(\"\")\n",
    );
    let at = |place: &str| stdout(&curios(&root, &["wonder", "--at", place], ""));

    for (place, line) in [
        ("brought.crs:4:17", "use /std/{Nat}; brought.crs:1:11"),
        (
            "brought.crs:4:25",
            "use /std/{Bool, print}; brought.crs:2:11",
        ),
        (
            "brought.crs:10:1",
            "use /std/{Bool, print}; brought.crs:2:17",
        ),
    ] {
        let answered = at(place);
        assert!(
            answered.contains(&format!("\n├─ {line}\n")),
            "{place}: {answered}"
        );
    }
    for place in ["brought.crs:8:5", "brought.crs:1:11"] {
        let answered = at(place);
        assert!(!answered.contains("├─ use "), "{place}: {answered}");
    }
}

/// A module on standard input: a type, and a module of one name.
const LOOSE: &str = "pub struct Box: pub Type {\n    held: /std/Nat,\n}\n\npub mod Owner {\n    pub def one: /std/Nat =\n        1;\n}\n";

/// A declaration and a module of a text checked on its own are named by the path they are written at, from the root.
#[test]
fn a_loose_modules_names_are_asked_from_the_root() {
    let root = temporary("loose-names");
    fs::create_dir_all(&root).unwrap();
    let named = |path: &str| {
        let answered = curios(&root, &["wonder", "--name", path, "-"], LOOSE);
        assert!(
            answered.status.success(),
            "{path}: {}",
            String::from_utf8_lossy(&answered.stderr)
        );

        stdout(&answered)
    };

    let declared = named("/Box");
    assert!(
        declared.starts_with("/Box\n") && declared.contains("pub struct Box: pub Type"),
        "{declared}"
    );
    let module = named("/Owner");
    assert!(
        module.starts_with("/Owner\n│  public module, exposing 1 name\n"),
        "{module}"
    );
    // The library's names answer beside the module's own.
    assert!(named("/std/Nat").starts_with("/std/Nat\n"));
}

/// `/` names the subject's root module: a module's and a program's list what stands there. A library's stands at its mount and the root is nobody's, so it names nothing, and a view, which is of a declaration, is refused in words.
#[test]
fn the_root_is_asked_for_by_a_slash() {
    let root = project("root-named");
    let program = format!("{LOOSE}\n/std/print(\"\")\n");

    for text in [LOOSE, program.as_str()] {
        let listed = curios(&root, &["wonder", "--name", "/", "-"], text);
        let answer = stdout(&listed);
        assert!(
            listed.status.success(),
            "{}",
            String::from_utf8_lossy(&listed.stderr)
        );
        assert!(
            answer.starts_with("/\n│  module, exposing 1 name and 1 module\n"),
            "{answer}"
        );
        assert!(
            answer.contains("pub struct Box: pub Type")
                && answer.contains("pub mod Owner, exposing 1 name"),
            "{answer}"
        );
    }

    let refused = |arguments: &[&str], text: &str, headline: &str| {
        let output = curios(&root, arguments, text);
        let said = String::from_utf8_lossy(&output.stderr).into_owned();
        assert_eq!(output.status.code(), Some(1), "{arguments:?}: {said}");
        assert!(said.contains(headline), "{arguments:?}: {said}");
        assert!(output.stdout.is_empty(), "{arguments:?}");
    };
    refused(
        &["wonder", "--name", "/", "lib.crs"],
        "",
        "unknown declaration",
    );
    for view in [
        &["--witnesses"][..],
        &["--stage", "core"],
        &["--stage", "cps"],
        &["--footprint"],
    ] {
        let arguments = [&["wonder", "--name", "/"][..], view, &["-"]].concat();
        refused(&arguments, &program, "not a declaration");
    }
}
