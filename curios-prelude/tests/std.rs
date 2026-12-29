//! The library's own claims, written in Curios as the `tests` modules of `/std`, run as `curios test` runs a package's: the package at [`std_directory`] tested through `curios::test_subjects`, one Rust test per module of tests narrowed to it, each test run in an instantiation of its own under the mock host. Beside them, the claims too large to write by hand: every Unicode conformance case, and the edges of every property's runs and every mapping's records, as programs this file writes.
//!
//! One Rust test per module of tests, because nextest runs each in a process of its own: the modules' back ends run on every core, and a failure names the module. The first process to ask compiles the tested `/std` over the archived one, so only its tests are elaborated, and files it into one cabinet under the build's scratch directory, where every other reads it ([`opened`]). Each then compiles the program of its own module's tests and files that beside it, so a rerun of an unchanged build compiles nothing.

use {
    curios::{Cwasm, Outcome, TestSubject, test_subjects, test_support::*},
    curios_common::{Authored, Qualifier, Style, fill},
    curios_native::{ForeignBindings, TestEnd, test_support::*},
    curios_package::{Cabinet, Selection, Sought},
    curios_pipeline::{Fold, Judging, Progress, Took, compile_with_prelude},
    curios_prelude_build::{std_directory, std_source},
    curios_surface::{Entrypoint, Overlay, RootSource, ScopedUnit},
    curios_unicode::{
        east_asian_width, grapheme_break, indic_conjunct_break, is_alphabetic, is_control,
        is_default_ignorable, is_emoji_presentation, is_extended_pictographic, is_white_space,
        test_support::*,
    },
    curios_verdict::Verdicts,
    curios_wonder::{Severity, Subject, diagnostics},
    std::{
        env,
        fs::{self, File},
        io,
        path::Path,
        slice,
    },
};

/// One `#[test]` per module of tests `/std` declares, each by the subject it stands in — none for the root's own — and the roster [`every_test_stands_in_a_rostered_module`] holds the library against, declared from one list so the two cannot disagree.
macro_rules! claims {
    ($($name:ident => [$($subject:literal),*]),* $(,)?) => {
        $(
            #[test]
            fn $name() {
                run_module(&tests_of(&[$($subject),*]));
            }
        )*

        const ROSTER: &[&[&str]] = &[$(&[$($subject),*]),*];
    };
}

claims! {
    root => [],
    str => ["Str"],
    char => ["Char"],
    channel => ["Channel"],
    box_ => ["Box"],
    rand => ["rand"],
    uuid => ["Uuid"],
    json => ["Json"],
    toml => ["Toml"],
    parse => ["Parse"],
    map => ["Map"],
    set => ["Set"],
    path => ["Path"],
    fmt => ["Fmt"],
    time => ["time"],
    nat => ["Nat"],
    int => ["Int"],
    flt => ["Flt"],
    bytes => ["Bytes"],
    bytes_sized => ["Bytes", "Sized"],
    list => ["List"],
    list_sized => ["List", "Sized"],
    io => ["Io"],
    io_error => ["Io", "Error"],
    io_latch => ["Io", "Latch"],
    io_try => ["Io", "Try"],
    program => ["Program"],
    cli => ["Cli"],
    tcp_port => ["tcp", "Port"],
    serial_baud => ["Serial", "Baud"],
    http => ["http"],
    http_client => ["http", "Client"],
    tui => ["Tui"],
}

/// The module of tests `subject` declares, `/std/<subject>/tests` for a path of one segment or more, or the root's own, `/std/tests`, for none.
fn tests_of(subject: &[&str]) -> Qualifier {
    Qualifier::from(
        ["std"]
            .into_iter()
            .chain(subject.iter().copied())
            .chain(["tests"]),
    )
}

/// The cabinet every test files what it compiled into, under this build's scratch directory: keyed by the test binary's own digest, as every cabinet is keyed by its compiler's, so a rebuilt compiler finds nothing it did not compile. It holds the tested library.
///
/// **The library is compiled by the first test to ask and read by every other.** Nextest starts a test a core at once, each a process of its own, and each would find no library filed and elaborate every test it declares. So whoever holds the lock compiles and files that one unit, or finds it filed, while the rest wait for that alone: the program of a module's tests is each test's own, compiled beside the others' once the lock is given up. The lock is the open file's, so a process that ends while it holds it gives it up too, and leaves the library filed whole or not at all.
fn opened() -> Verdicts {
    let directory = Path::new(env!("CARGO_TARGET_TMPDIR")).join("claims");
    fs::create_dir_all(&directory).expect("a directory of the build's own is made");
    let lock =
        File::create(directory.join("lock")).expect("a directory of the build's own is written");
    lock.lock().expect("a file of the build's own is locked");

    // What this run was told where the library was refused, which each later test answers with: they wait for one another here, and compiling it again would say the same.
    let refused = directory.join("refused");
    let run = env::var("NEXTEST_RUN_ID").ok();
    if let Some(run) = &run
        && refused.exists()
    {
        let told = fs::read_to_string(&refused).expect("a file of the build's own is read");
        if let Some(report) = told.strip_prefix(&format!("{run}\n")) {
            panic!("the standard library's tests are refused:\n{report}");
        }
    }

    // In a handle of its own: one keeps what a compilation placed, and the caller's is of the program it compiles next.
    let verdicts = || Verdicts::at(Cabinet::of(&directory, None));
    Fold::new(
        &Judging::default(),
        &[std_source().tested()],
        Some(&verdicts()),
    )
    .units(
        &mut |progress| {
            if let Progress::Filed { took, .. } = progress {
                assert!(
                    matches!(took, Ok(Took::Stored)),
                    "the scratch cabinet takes the library: {took:?}"
                );
            }
        },
        |_, _| Ok(()),
    )
    .unwrap_or_else(|error| {
        if let Some(run) = &run {
            fs::write(&refused, format!("{run}\n{error}"))
                .expect("a file of the build's own is written");
        }
        panic!("the standard library's tests are refused:\n{error}")
    });

    verdicts()
}

/// File what a test program was built into, which the scratch cabinet takes.
fn filed(file: &dyn Fn() -> io::Result<Took>) {
    let took = file().expect("a directory of the build's own is written");
    assert_eq!(took, Took::Stored, "the scratch cabinet takes the program");
}

/// The library's one test subject: the package at [`std_directory`] as `curios test` selects it there.
fn library() -> TestSubject {
    let selection = Selection::of(
        Sought::Nothing,
        None,
        &std_directory(),
        &Overlay::default(),
        None,
    )
    .unwrap_or_else(|refusal| {
        panic!(
            "the standard library's package is refused: {}",
            refusal.render()
        )
    });
    start_test_engine();
    let mut subjects = test_subjects(selection)
        .unwrap_or_else(|error| panic!("the standard library is no test subject:\n{error}"));

    assert_eq!(subjects.len(), 1, "the standard library is one library");
    subjects.remove(0)
}

/// **The standard library's test modules lint clean**, decided as `curios check` decides the package: the library's declarations kept from the archive with the records they were elaborated to, and each test module elaborated over it — or the unit restored from the cabinet the claims file into, whose lints are the ones a compile decides. `curios-prelude`'s `every_authored_source_is_lint_clean` holds the library by its archive alone, which elaborates no test, so what a test module's site binds is held here.
#[test]
fn every_test_module_lints_clean() {
    let found = diagnostics(
        &Judging::default(),
        Subject::Unit {
            scoped: ScopedUnit {
                scope: Vec::new(),
                unit: std_source().tested(),
            },
        },
        &Overlay::default(),
        Some(&opened()),
        &mut |_| {},
    )
    .diagnostics
    .into_iter()
    .filter(|diagnostic| matches!(diagnostic.severity, Severity::Lint | Severity::Error))
    .map(|diagnostic| diagnostic.rendered(&Style::plain()))
    .collect::<Vec<_>>();

    assert!(
        found.is_empty(),
        "{} findings:\n\n{}",
        found.len(),
        found.join("\n\n")
    );
}

/// Every test `/std` declares, by its path: read off its lowering, which holds each test a program of them would schedule or leave out, with none of them elaborated.
fn declared() -> Vec<Authored> {
    Fold::new(&Judging::default(), &[], None)
        .lowered_unit(&std_source().tested(), &mut |_| {}, |_, text| {
            text.core()
                .tests()
                .iter()
                .map(|test| *test.authored().expect("a test is declared by a name"))
                .collect()
        })
        .unwrap_or_else(|error| panic!("the standard library does not lower:\n{error}"))
}

/// Compile the tested `/std` with the tests at or under `module` scheduled, and run each of them.
///
/// Failures are collected rather than raised at the first. Each test runs in an instantiation of its own, so one failing says nothing about the rest, and a run that stopped early would hide every test after it.
fn run_module(module: &Qualifier) {
    let subject = library();
    let verdicts = subject.filed(|_| Some(opened()));
    let tested = subject
        .compile::<Cwasm>(
            &Judging::default(),
            verdicts.as_ref(),
            slice::from_ref(module),
            |_| {},
            |_| {},
            filed,
        )
        .unwrap_or_else(|error| panic!("`{}` failed to compile:\n{error}", module.join()));
    let run = tested
        .loaded(&subject)
        .unwrap_or_else(|refusal| {
            panic!("`{}` failed to load: {}", module.join(), refusal.render())
        })
        .unwrap_or_else(|| panic!("`{}` declares no tests", module.join()));

    let mut passed = 0usize;
    let mut failures = String::new();
    for (index, record) in tested.scheduled().enumerate() {
        let mut held = None;
        let end = run.run(index, |arguments| {
            let (host, io) = MockHost::builder().args(arguments).build();
            held = Some(io);
            host
        });
        let reported = held.map_or_else(String::new, |io| {
            String::from_utf8_lossy(&io.output()).into_owned()
        });

        let failed = match end {
            Ok(TestEnd::Returned(records)) => match Outcome::of(&records) {
                // The test returned and reported nothing it checked failed.
                Ok(outcome) if outcome.held() => None,
                // What the test found, drawn as this suite draws it, beneath what it wrote; its path is what only the schedule knows.
                Ok(outcome) => Some(format!("failed\n{reported}{:#?}", outcome.failures)),
                Err(why) => Some(format!("reported no failed check: {why}\n{reported}")),
            },
            // An exit is a failure whatever its code: an outcome is reported by a run that returns, never exited with.
            Ok(TestEnd::Exited(code)) => Some(format!("exited {code}\n{reported}")),
            Err(error) => Some(format!("{error}\n{reported}")),
        };
        match failed {
            None => passed += 1,
            Some(failed) => failures.push_str(&format!("{}: {failed}\n", record.join())),
        }
    }

    eprintln!("{}: {passed} passed", module.join());

    assert!(failures.is_empty(), "\n{failures}");
}

/// A test outside every rostered module would be run by nothing and silently pass, which is the one failure mode this arrangement has that a test per declaration does not; and a rostered module holding none would run nothing.
#[test]
fn every_test_stands_in_a_rostered_module() {
    let modules = ROSTER
        .iter()
        .map(|subject| tests_of(subject))
        .collect::<Vec<_>>();
    let declared = declared();

    let unrostered = declared
        .iter()
        .filter(|test| !modules.iter().any(|module| test.scope().is_within(module)))
        .map(Authored::join)
        .collect::<Vec<_>>();
    let empty = modules
        .iter()
        .filter(|module| !declared.iter().any(|test| test.scope().is_within(module)))
        .map(Qualifier::join)
        .collect::<Vec<_>>();

    assert!(
        unrostered.is_empty(),
        "tests no rostered module holds: {unrostered:#?}"
    );
    assert!(
        empty.is_empty(),
        "rostered modules with no test: {empty:#?}"
    );
}

/// Every case of Unicode's `NormalizationTest.txt`, at the version `curios-unicode` pins, normalizes through `/std/Str/normalize` as the database states: each of its five columns brought to each form is the column the file states for that form, one program reading every case from its standard input, a case a line and its columns a tab apart, and printing each one normalized otherwise.
#[test]
fn every_conformance_case_normalizes_through_the_library_as_the_database_states() {
    let cases = normalization_cases()
        .iter()
        .map(|case| {
            let columns = case.each_ref().map(|column| {
                let text: String = column
                    .iter()
                    .map(|&scalar| {
                        char::from_u32(scalar).expect("a conformance case holds scalars")
                    })
                    .collect();
                assert!(
                    !text.contains(['\t', '\n']),
                    "a column holds no separator: {text:?}"
                );
                text
            });
            columns.join("\t")
        })
        .collect::<Vec<_>>();
    assert!(cases.len() > 10_000, "only {} cases", cases.len());
    let program = r#"
        use /std/{Str, List, Bool, Spell, Io, Proc, print}
        use /std/ops/{Monad}
        use /std/Str/{Form}

        def all_become(columns: List(Str), form: Form, expected: Str) -> Bool =>
            Bool/not(List/any(columns, (column) => Bool/not(Str/normalize(column, form) == expected)));

        def holds(columns: List(Str)) -> Bool =>
            match columns
            | [source, nfc, nfd, nfkc, nfkd] =>
                all_become([source, nfc, nfd], Form/nfc(), nfc)
                    && all_become([nfkc, nfkd], Form/nfc(), nfkc)
                    && all_become([source, nfc, nfd], Form/nfd(), nfd)
                    && all_become([nfkc, nfkd], Form/nfd(), nfkd)
                    && all_become([source, nfc, nfd, nfkc, nfkd], Form/nfkc(), nfkc)
                    && all_become([source, nfc, nfd, nfkc, nfkd], Form/nfkd(), nfkd)
            | _ => false
            end;

        def otherwise(input: Io/Reader(Proc/Input), found: List(Str)) -> Io/Try(Io/Error, List(Str)) =>
            match Io/Reader/line_text(input)!
            | none() => Io/Try/pure(found)
            | some(line) =>
                match holds(Str/split(line, "\t"))
                | true => otherwise(input, found)
                | false => otherwise(input, [Spell/spell(line), ..found])
                end
            end;

        def execute() -> Io/Try(Io/Error, {}) =>
            let input = Io/Reader/new(Proc/stdin)!;
            let found = otherwise(input, [])!;
            Monad/lift(print(Str/flatten(List/map(found, (case) => Str/concat(case, "\n")))));

        execute()
        "#;

    let otherwise = printed(program, cases);

    assert!(otherwise.is_empty(), "normalized otherwise:\n{otherwise}");
}

/// What `program` prints, compiled against the prelude alone and run under the mock host with `stdin` on its standard input.
fn printed(program: &str, stdin: impl IntoIterator<Item = String>) -> String {
    let entrypoint: Entrypoint = program.parse().expect("the program parses");
    let (module, foreigns) = compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .unwrap_or_else(|error| panic!("the program failed to compile:\n{error}"));
    let (host, io) = MockHost::builder().stdin_lines(stdin).build();
    run_wasm(&module, foreigns, host, ForeignBindings::empty()).expect("the program runs");

    String::from_utf8(io.output()).expect("the program prints text")
}

/// The text of a run of scalars as a Curios string literal spells it, each by its escape.
fn literal(scalars: &[u32]) -> String {
    let escaped: String = scalars
        .iter()
        .map(|scalar| format!("\\u{{{scalar:X}}}"))
        .collect();

    format!("\"{escaped}\"")
}

/// Every case of Unicode's `GraphemeBreakTest.txt`, at the version `curios-unicode` pins, segments through `/std/Str/graphemes` into the clusters the database states: one program over every case, printing each one segmented otherwise.
#[test]
fn every_conformance_case_segments_through_the_library_as_the_database_states() {
    let cases = grapheme_break_cases()
        .iter()
        .map(|case| {
            let clusters: Vec<String> = case.iter().map(|cluster| literal(cluster)).collect();
            format!("({}, [{}])", literal(&case.concat()), clusters.join(", "))
        })
        .collect::<Vec<_>>()
        .join(",\n        ");
    let program = fill!(
        r#"
        use /std/{Str, List, Bool, Spell, print}

        def cases: List({Str, List(Str)}) =
            [
                ${cases}];

        def otherwise: List({Str, List(Str)}) =
            List/filter(cases, (case) => Bool/not(Str/graphemes(case.0) == case.1));

        print(Str/flatten(List/map(otherwise, (case) => Str/concat(Spell/spell(case.0), "\n"))))
        "#,
        cases
    );

    let otherwise = printed(&program, []);

    assert!(otherwise.is_empty(), "segmented otherwise:\n{otherwise}");
}

/// A program printing what `answer`, its declaration `answer(c: Char) -> Str` written over the imports `head` adds, answers of each scalar read on standard input, one line a scalar.
fn answering(head: &str, answer: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Str, Char, Option, Io, Proc, print}
        ${head}

        ${answer}

        def each(r: Io/Reader(Proc/Input)) -> Io/Try(Io/Error, {}) =>
            let line = Io/Reader/line_text(r)!;
            match line
            | none() => Io/Try/pure(())
            | some(text) =>
                let shown =
                    match Option/bind(Nat/try_of_str(text), Char/try_of_nat)
                    | some(c) => answer(c)
                    | none() => "unread"
                    end;
                let _ = print(Str/concat(shown, "\n"))!;
                each(r)
            end;

        def main() -> Io/Try(Io/Error, {}) =>
            let r = Io/Reader/new(Proc/stdin)!;
            each(r);

        main()
        "#,
        head,
        answer
    )
}

/// The scalars where `key` changes, each with the scalar before it, and the last scalar: every run's first and last scalar and those just outside it, which is where a misread of the packed runs — their order, their width, a search by halves stopping short — would show.
fn edges(key: impl Fn(char) -> String) -> Vec<char> {
    let mut scalars: Vec<char> = Vec::new();
    let mut previous: Option<(char, String)> = None;
    for scalar in (0..=0x10_FFFF).filter_map(char::from_u32) {
        let answer = key(scalar);
        if previous
            .as_ref()
            .is_none_or(|(_, before)| *before != answer)
        {
            if let Some((before, _)) = previous.take()
                && scalars.last() != Some(&before)
            {
                scalars.push(before);
            }
            scalars.push(scalar);
        }
        previous = Some((scalar, answer));
    }
    scalars.push('\u{10FFFF}');

    scalars
}

/// Each of `scalars` that `program`, as [`answering`] writes one, answers otherwise than `database` does, with both answers.
fn answered_otherwise(
    program: &str,
    scalars: &[char],
    database: impl Fn(char) -> String,
) -> Vec<String> {
    let printed = printed(
        program,
        scalars.iter().map(|&scalar| u32::from(scalar).to_string()),
    );
    let lines: Vec<&str> = printed.lines().collect();
    assert_eq!(
        lines.len(),
        scalars.len(),
        "the program answers each scalar on a line of its own"
    );

    scalars
        .iter()
        .zip(&lines)
        .filter(|&(&scalar, line)| database(scalar) != **line)
        .map(|(&scalar, line)| {
            format!(
                "U+{:04X}: {line}, where the database answers {}",
                u32::from(scalar),
                database(scalar)
            )
        })
        .collect()
}

/// What `/std/Char` answers of a scalar's properties, as [`answering`] takes it.
const PROPERTIES: [&str; 2] = [
    "use /std/{Spell}\nuse /std/Char/{GraphemeBreak, IndicConjunctBreak, EastAsianWidth}",
    r#"
    def answer(c: Char) -> Str =>
        Str/join([
            Spell/spell(GraphemeBreak/of(c)),
            Spell/spell(IndicConjunctBreak/of(c)),
            Spell/spell(EastAsianWidth/of(c)),
            Spell/spell(Char/is_extended_pictographic(c)),
            Spell/spell(Char/is_emoji_presentation(c)),
            Spell/spell(Char/is_cased(c)),
            Spell/spell(Char/is_case_ignorable(c)),
            Spell/spell(Char/is_lower(c)),
            Spell/spell(Char/is_upper(c)),
            Spell/spell(Char/is_alpha(c)),
            Spell/spell(Char/is_whitespace(c)),
            Spell/spell(Char/is_control(c)),
            Spell/spell(Char/is_default_ignorable(c))], " ");
    "#,
];

/// `curios-unicode`'s answer for `scalar`, spelled as [`PROPERTIES`] prints `/std/Char`'s.
fn database(scalar: char) -> String {
    format!(
        "GraphemeBreak/{}() IndicConjunctBreak/{}() EastAsianWidth/{}() {} {} {} {} {} {} {} {} {} {}",
        grapheme_break(scalar).sys_name(),
        indic_conjunct_break(scalar).sys_name(),
        east_asian_width(scalar).sys_name(),
        is_extended_pictographic(scalar),
        is_emoji_presentation(scalar),
        is_cased(scalar),
        is_case_ignorable(scalar),
        is_lowercase(scalar),
        is_uppercase(scalar),
        is_alphabetic(scalar),
        is_white_space(scalar),
        is_control(scalar),
        is_default_ignorable(scalar),
    )
}

/// `/std/Char` answers every property as `curios-unicode` does at every run's edges, and where the page of its table ends, which is one of them: U+0102 is a capital and U+0103 a small letter.
#[test]
fn the_library_reads_every_property_as_the_database_does_at_every_run_s_edges() {
    let [head, answer] = PROPERTIES;
    let wrong = answered_otherwise(&answering(head, answer), &edges(database), database);

    assert!(
        wrong.is_empty(),
        "{} scalars read otherwise:\n{}",
        wrong.len(),
        wrong.join("\n")
    );
}

/// What `/std/Char` maps a scalar to, each mapping's scalars in decimal, as [`answering`] takes it.
const MAPPINGS: [&str; 2] = [
    "use /std/{List}",
    r#"
    def spelled(s: Str) -> Str =>
        Str/join(List/map(Str/to_list(s), (m) => Nat/to_str(Char/to_nat(m))), ",");

    def answer(c: Char) -> Str =>
        Str/join([
            spelled(Char/to_upper(c)),
            spelled(Char/to_lower(c)),
            spelled(Char/to_casefold(c))], " ");
    "#,
];

/// What the database's rows map `scalar` to, spelled as [`MAPPINGS`] prints `/std/Char`'s.
fn mapped(scalar: char) -> String {
    let spelled = |mapped: Vec<u32>| {
        mapped
            .iter()
            .map(u32::to_string)
            .collect::<Vec<_>>()
            .join(",")
    };
    let scalar = u32::from(scalar);

    format!(
        "{} {} {}",
        spelled(uppercase(scalar)),
        spelled(lowercase(scalar)),
        spelled(casefold(scalar))
    )
}

/// How what the database maps `scalar` to stands to it: each mapping's first scalar as a distance from `scalar`, the others as they are, so every scalar a record steps through answers alike and its edges are where the answer changes.
fn shape(scalar: char) -> String {
    let scalar = u32::from(scalar);
    let relative = |mapped: Vec<u32>| {
        let distance = i64::from(mapped[0]) - i64::from(scalar);
        format!("{distance}{:?}", &mapped[1..])
    };

    format!(
        "{} {} {}",
        relative(uppercase(scalar)),
        relative(lowercase(scalar)),
        relative(casefold(scalar))
    )
}

/// `/std/Char` maps case as the database's rows do at every record's edges, and at every scalar of a record that steps by two, whose answer alternates.
#[test]
fn the_library_maps_case_as_the_database_does_at_every_record_s_edges() {
    let [head, answer] = MAPPINGS;
    let wrong = answered_otherwise(&answering(head, answer), &edges(shape), mapped);

    assert!(
        wrong.is_empty(),
        "{} scalars mapped otherwise:\n{}",
        wrong.len(),
        wrong.join("\n")
    );
}
