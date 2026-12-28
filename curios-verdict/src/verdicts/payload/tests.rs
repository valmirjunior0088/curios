//! What the payload family does across two invocations of one target.
//!
//! Every test here compiles for real and asks the question a caller asks — was this invocation served from the cabinet — rather than reading the cabinet's internals. Asserting on a payload's address would pass just as happily with verification broken.
//!
//! The address parts and their separation are the `address` module's to test, and are: this file is about the *record*, which is what stands between an address and a stale answer.

use {
    super::*,
    curios_abi::{ForeignFunction, WireResults, WireReturn, WireType},
    curios_common::{RootKind, fill, test_support::*},
    curios_package::Cabinet,
    curios_pipeline::{Cache, Fold, Judging},
    curios_surface::{open_entrypoint, read_module},
    curios_wasm::{Names, to_bytes},
    std::{
        fs,
        path::{Path, PathBuf},
    },
};

/// The engine invocations here file for: the one part of a payload's record this crate is handed rather than computes, and one test alone is about two.
const ENGINE: &str = "test-engine";

/// What one invocation did.
struct Invocation {
    /// Whether the cabinet answered instead of the compiler.
    reused: bool,
    /// The payload, however it was obtained.
    payload: Vec<u8>,
    /// What the cabinet answered of the payload it was handed: nothing where it answered in place of the compiler.
    took: Option<io::Result<Took>>,
}

/// One invocation of `target`, standing in `directory`, over exactly what its manifest declares.
///
/// The same sequence `payload_of` runs — consult, compile what must be compiled, file what was made — minus the terminal it reports to.
fn invoke(directory: &Path, target: Option<&str>) -> Invocation {
    invoke_over(directory, target, Vec::new(), None, ENGINE)
}

/// [`invoke`] over a scope whose front is already built, for the one unit a directory cannot supply, filing into the cabinet `cabinet` names or the project's own, for the engine `engine` to run.
fn invoke_over(
    directory: &Path,
    target: Option<&str>,
    mut scope: Vec<RootSource>,
    cabinet: Option<&Path>,
    engine: &str,
) -> Invocation {
    // These fixtures declare their executables, asked by name or, with none named, the package's default.
    let sought = match target {
        Some(name) => curios_package::Sought::Name(name.to_string()),
        None => curios_package::Sought::Nothing,
    };
    let program = match curios_package::Selection::of(
        sought,
        None,
        directory,
        &curios_surface::Overlay::default(),
        cabinet,
    )
    .expect("a governed package")
    {
        curios_package::Selection::Program(program) => program,
        curios_package::Selection::Entire(entire) => {
            entire.default_program().expect("a governed package")
        }
        curios_package::Selection::Library(_) | curios_package::Selection::Module(_) => {
            panic!("these fixtures declare their executables")
        }
    };
    let Some(home) = program.home() else {
        panic!("these fixtures declare their executables");
    };
    let curios_package::Entry::File(entry) = program.entry() else {
        panic!("these fixtures declare their executables");
    };
    let entry = entry.clone();
    let package = home.package.clone();
    let package_root = home.package_root();
    let name = home.executable.clone();
    let cabinet = home.cabinet.clone();
    scope.extend(program.into_units());

    // Told which executable its entry is, as the command line tells it: the unit of the entry's own declarations is filed too, and is none of the units the payload counts.
    let verdicts = Verdicts::at(cabinet).executing(&package, &name);
    let (entrypoint, loader, source) =
        open_entrypoint(&entry, Some(&package_root)).expect("the entry parses");
    let program = Program {
        package: &package,
        executable: &name,
        entry: source
            .name()
            .expect("a declared entry is named by its package"),
        text: source.text(),
        loader: &loader,
        tests: None,
    };

    let sources = scope.iter().map(UnitSource::mounted).collect::<Vec<_>>();
    // The rows come back beside the payload and are dropped here: what this suite asks is whether the *payload* was believed, and a hit has already held the rows to their digest.
    if let Some((payload, _foreigns)) =
        verdicts.payload_get(&program, &sources, Runs::Native { engine })
    {
        return Invocation {
            reused: true,
            payload,
            took: None,
        };
    }

    let (module, foreigns) = Fold::new(&Judging::default(), &scope, Some(&verdicts as &dyn Cache))
        .compile(&entrypoint, &loader, &mut |_| {}, &mut |_| {})
        .expect("the package compiles");

    // The module's own bytes stand in for machine code: the cabinet digests a payload and never reads it, and nothing here runs one.
    let payload =
        to_bytes(&module, Names::Written).expect("the module keeps to its engines' limits");
    let took = verdicts.payload_put(
        &program,
        &sources,
        &payload,
        &foreigns,
        Runs::Native { engine },
    );

    Invocation {
        reused: false,
        payload,
        took: Some(took),
    }
}

/// [`invoke`] over the governing package's sole executable.
fn run(root: &Path) -> Invocation {
    invoke(root, None)
}

/// [`run`], filing into the cabinet `shared` names, as every project of a run under one named cabinet does.
fn run_in(root: &Path, shared: &Path) -> Invocation {
    invoke_over(root, None, Vec::new(), Some(shared), ENGINE)
}

/// `root`'s manifest with a path dependency on the package at `directory` appended — the only way another unit enters a compilation.
fn declaring(root: &Path, name: &str, directory: &Path) -> String {
    let manifest = fs::read_to_string(root.join("curios.toml")).expect("a manifest to extend");

    fill!(
        "${manifest}\n[dependencies]\n${name} = { path = ${directory} }\n",
        manifest,
        name,
        directory = format!("{directory:?}")
    )
}

/// A directory of its own, in this file's family.
fn temporary(name: &str) -> Temporary {
    Temporary::new("payload", name)
}

fn write(root: &Path, path: &str, contents: &str) {
    let path = root.join(path);
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, contents).unwrap();
}

/// A package declaring one executable, whose entry reads its library.
///
/// The entry's own modules are the other half of what a payload's record covers, and they mount at the *empty* prefix: `mod greeting` in `app.crs` reads `greeting.crs` beside it and is spelled `/greeting`. [`ENTRY_WITH_MODULE`] is the form that has one.
fn project(name: &str) -> Temporary {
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
    write(&root, "lib.crs", &library("library"));
    write(&root, "app.crs", "/std/print(/app/word)\n");

    root
}

/// An entry that declares a module of its own, so its loader has something to record.
const ENTRY_WITH_MODULE: &str = "mod greeting\n\n/std/print(/greeting/word)\n";

/// The package's library, saying `word`.
fn library(word: &str) -> String {
    format!("pub def word : /std/Str =\n    \"{word}\";\n")
}

/// A module of the entry's own, saying `word`.
fn greeting(word: &str) -> String {
    format!("pub def word : /std/Str =\n    \"{word}\";\n")
}

/// The native payloads the cabinet holds for the project at `root`, each by its file: none for a cabinet that was never created, which is what a refusal to file leaves behind.
fn payloads(root: &Path) -> Vec<PathBuf> {
    Cabinet::of(root, None).payload_files(Runs::Native { engine: ENGINE }.target())
}

/// How many payloads the cabinet holds for the project at `root`.
fn filed(root: &Path) -> usize {
    payloads(root).len()
}

/// The one payload's file, for a test that has to damage what is in it.
fn payload_of(root: &Path) -> PathBuf {
    let mut filed = payloads(root);

    assert_eq!(filed.len(), 1, "these fixtures build one executable");

    filed.pop().unwrap()
}

/// The point of the thing: a program nothing has changed is not compiled again, and what comes back is what the compile produced.
#[test]
fn an_unchanged_program_is_reused() {
    let root = project("unchanged");

    let first = run(&root);
    assert!(!first.reused, "nothing is stored for the first invocation");

    let second = run(&root);
    assert!(second.reused, "and the second finds what the first filed");
    assert_eq!(
        first.payload, second.payload,
        "and it is the payload the compile produced, byte for byte — which is what lets `run` execute it and `compile` bundle it without either knowing where it came from"
    );
}

/// The address carries no file contents, so it is the *record* that has to notice an edit — and the entry's own header is the one file no loader ever reads, so nothing but the record's separate entry half can catch this.
#[test]
fn an_edited_entry_is_not_reused() {
    let root = project("edited-entry");

    run(&root);
    assert!(run(&root).reused, "filed by the first invocation");

    write(&root, "app.crs", "/std/print(\"rewritten\")\n");
    assert!(!run(&root).reused, "and refused once the entry differs");
    assert!(
        run(&root).reused,
        "the recompile refiles, so the next invocation hits again"
    );
}

/// A payload is machine code one engine runs, so a payload filed for another engine is a miss: its record names the engine, and the address names none, so the other engine's filing replaced it.
#[test]
fn another_engines_payload_is_a_miss() {
    let root = project("engines");
    let on = |engine| invoke_over(&root, None, Vec::new(), None, engine).reused;

    on("one");
    assert!(on("one"), "an engine's own payload is a hit");
    assert!(!on("two"), "another engine's is not");
    assert!(
        !on("one"),
        "and the second engine's filing replaced the first's"
    );
}

/// What an interrupted filing left staged beside the payloads is taken away by the next filing there once no filing could still be writing it, and a staging younger than that is left to the filer it may belong to.
#[test]
fn a_filing_sweeps_a_staging_older_than_any_filing() {
    let root = project("swept");
    run(&root);

    let aged = payload_of(&root).with_file_name("aged.1.part");
    let fresh = payload_of(&root).with_file_name("fresh.2.part");
    fs::write(&aged, "half a payload").unwrap();
    fs::write(&fresh, "half a payload").unwrap();
    fs::File::options()
        .write(true)
        .open(&aged)
        .and_then(|file| file.set_modified(SystemTime::now() - crate::STALE))
        .unwrap();

    write(&root, "app.crs", "/std/print(\"rewritten\")\n");
    assert!(!run(&root).reused, "an edited entry files again");

    assert!(!aged.exists(), "a staging past the grace is swept");
    assert!(fresh.exists(), "a staging within it is left");
}

/// A module the entry declares joins the compilation through the loader, and is recorded there. It cannot join without the entry's own text changing — that is the read-set closure — but a *changed* one has to be caught here.
#[test]
fn an_edited_module_of_the_entry_is_not_reused() {
    let root = project("edited-module");

    write(&root, "app.crs", ENTRY_WITH_MODULE);
    write(&root, "greeting.crs", &greeting("hello"));
    run(&root);
    assert!(run(&root).reused, "filed by the first invocation");

    write(&root, "greeting.crs", &greeting("goodbye"));
    assert!(
        !run(&root).reused,
        "and refused once a file its loader read differs"
    );
    assert!(run(&root).reused, "the recompile refiles");
}

/// A dependency's edit never reaches the payload's own record: it makes the unit stale, the chain undecidable, and the payload a miss by construction.
#[test]
fn an_edited_dependency_is_not_reused() {
    let root = project("edited-dependency");

    run(&root);
    assert!(run(&root).reused, "filed by the first invocation");

    write(&root, "lib.crs", &library("rewritten"));
    assert!(
        !run(&root).reused,
        "a stale unit is a stale payload, whatever the payload's own record says"
    );
    assert!(run(&root).reused, "the recompile refiles");
}

/// Changing what a program is compiled *against* invalidates the record and leaves the address where it was: a payload's address names its executable, and its record the engine and what every unit of the compilation contained. So an executable has one payload whatever it has been compiled against, and each configuration files over the last.
#[test]
fn a_changed_dependency_set_is_a_miss_at_the_same_address() {
    let shape = temporary("addressed-shape");
    write(
        &shape,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"shape\"\n"
        ),
    );
    write(&shape, "lib.crs", "pub def side : /std/Nat = 4;\n");

    let root = project("addressed");
    write(&root, "app.crs", "/std/print(/app/word)\n");

    run(&root);
    assert!(run(&root).reused, "one address, filed and found");
    assert_eq!(filed(&root), 1);

    // The dependency set is what the manifest declares, so changing it is a manifest edit — which is also what makes this test about a configuration rather than about a flag.
    let plain = fs::read_to_string(root.join("curios.toml")).expect("a manifest");
    let with_shape = declaring(&root, "shape", &shape);

    write(&root, "curios.toml", &with_shape);
    assert!(
        !run(&root).reused,
        "declaring another unit is a different compilation, which the record of the first does not vouch for"
    );
    assert_eq!(filed(&root), 1, "filed over the first, at the one address");
    assert!(run(&root).reused, "and found there");

    write(&root, "curios.toml", &plain);
    assert!(
        !run(&root).reused,
        "dropping the dependency again is a compilation the payload no longer holds"
    );
    assert_eq!(filed(&root), 1, "two configurations, one address");
}

/// Two executables of one package are two programs, so they are two payloads and neither answers for the other.
#[test]
fn two_executables_are_two_payloads() {
    let root = temporary("two-executables");

    write(
        &root,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[executables]\none = {}\ntwo = {}\n"
        ),
    );
    write(&root, "lib.crs", &library("shared"));
    write(&root, "one.crs", "/std/print(/app/word)\n");
    write(&root, "two.crs", "/std/print(\"different\")\n");

    let one = invoke(&root, Some("one"));
    let two = invoke(&root, Some("two"));
    assert!(!one.reused && !two.reused, "neither is stored yet");
    assert_ne!(one.payload, two.payload, "and they are different programs");

    assert_eq!(filed(&root), 2, "one address each");
    assert!(invoke(&root, Some("one")).reused);
    assert!(invoke(&root, Some("two")).reused);
}

/// The payload's own digest is in its record, so a payload whose artifact has been damaged is a miss here rather than a failure to deserialize at run time.
#[test]
fn a_corrupted_payload_is_not_reused() {
    let root = project("corrupted");

    run(&root);
    assert!(run(&root).reused, "filed by the first invocation");

    // The last byte is the artifact's: the record is framed ahead of it.
    let stored = payload_of(&root);
    let mut bytes = fs::read(&stored).unwrap();
    let last = bytes.len() - 1;
    bytes[last] ^= 0xff;
    fs::write(&stored, &bytes).unwrap();

    assert!(!run(&root).reused, "damaged bytes are not the bytes filed");
    assert!(run(&root).reused, "and the recompile repairs the payload");
}

/// The rows a payload is linked by are the ones filed with it. A row answering `Int` where the program was compiled against `Nat` is well formed and crosses alike, so only the digest tells it from the one filed.
#[test]
fn a_payload_whose_rows_were_changed_is_not_reused() {
    let root = project("rows");

    run(&root);
    assert!(run(&root).reused, "filed by the first invocation");

    let stored = payload_of(&root);
    let file = opened(&stored).expect("a framed payload");
    let mut record =
        curios_archive::from_bytes::<Record>(file.record()).expect("the record reads back");
    let artifact = file.artifact().expect("the payload reads");
    let written =
        curios_archive::from_bytes::<ForeignStore>(&record.foreigns).expect("the rows read back");

    let answering = |wire| WireReturn::Answers(WireResults::single(wire));
    let mut rows = ForeignStore::new();
    let mut changed = 0;
    for row in written.iter() {
        let mut row = ForeignFunction::clone(row);
        if row.signature.returns == answering(WireType::Nat) {
            row.signature.returns = answering(WireType::Int);
            changed += 1;
        }
        rows.register(row);
    }
    assert_ne!(changed, 0, "the program imports a row answering `Nat`");

    record.foreigns = curios_archive::to_bytes(&rows)
        .expect("the rows archive")
        .to_vec();
    let record = curios_archive::to_bytes(&record).expect("the record archives");
    replace(&stored, &record, &artifact).expect("the changed payload is filed");

    assert!(!run(&root).reused, "rows nobody filed are not believed");
    assert!(run(&root).reused, "and the recompile repairs the payload");
}

/// A payload is written beside its name and renamed into place, so an interrupted write leaves the payload as it was, or absent, with at most a staging file beside it that nothing reads. These are the states a cabinet can be found in, and each reads as a miss or as the intact object it is.
#[test]
fn no_state_a_cabinet_is_left_in_reads_as_a_hit_it_is_not() {
    let root = project("interrupted");

    run(&root);
    assert!(run(&root).reused, "filed by the first invocation");

    let payload = payload_of(&root);
    let filed = fs::read(&payload).unwrap();
    let restore = || fs::write(&payload, &filed).unwrap();

    // A write interrupted before its rename: the payload is absent and a staging file sits beside where it would be.
    let staged = payload.with_extension("0.part");
    fs::rename(&payload, &staged).unwrap();
    assert!(
        !run(&root).reused,
        "a staging file is not a payload, whatever it holds"
    );
    fs::remove_file(&staged).unwrap();
    restore();

    // A payload cut short past its record, which the record's own digest catches.
    fs::write(&payload, &filed[..filed.len() - 1]).unwrap();
    assert!(
        !run(&root).reused,
        "a truncated artifact is not the artifact filed"
    );
    restore();

    // A payload cut short inside its record, which is not framed at all.
    fs::write(&payload, &filed[..24]).unwrap();
    assert!(
        !run(&root).reused,
        "a file that will not read back as a payload is ignored"
    );
    restore();

    assert!(run(&root).reused, "and the intact payload still answers");
}

/// A payload filed by one project must not answer for another's, even when both address it identically — which two projects declaring a package and an executable of one name always do.
///
/// A cabinet is shared wherever one is named for every project a run sees, so this is reachable. The dependency sits outside both projects and is read from that one path by each, standing in for the `sources/` tree `curate` materializes — so the *units* legitimately cross and only the payload's own record can refuse this.
#[test]
fn a_payload_does_not_answer_for_another_projects_program() {
    let shape = temporary("aliasing-shape");
    write(
        &shape,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"shape\"\n"
        ),
    );
    write(&shape, "lib.crs", "pub def word : /std/Str = \"shared\";\n");

    let manifest = concat!(
        "compiler = \"",
        env!("CARGO_PKG_VERSION"),
        "\"\nname = \"tool\"\n\n[executables]\ntool = {}\n"
    );
    let (mine, theirs) = (temporary("aliasing-mine"), temporary("aliasing-theirs"));
    write(&mine, "curios.toml", manifest);
    write(&theirs, "curios.toml", manifest);
    write(&mine, "tool.crs", "/std/print(/shape/word)\n");
    write(&theirs, "tool.crs", "/std/print(\"theirs\")\n");

    // Both declare it, because the premise is that they address identically: one source outside either project, reached by each through its own manifest.
    for project in [&mine, &theirs] {
        let declared = declaring(project, "shape", &shape);
        write(project, "curios.toml", &declared);
    }

    let shared = temporary("aliasing-shared");
    let filed = run_in(&theirs, &shared);
    assert!(!filed.reused);

    let asked = run_in(&mine, &shared);
    assert!(
        !asked.reused,
        "their record names their entry, which is not mine to have compiled"
    );
    assert_ne!(
        asked.payload, filed.payload,
        "and what came back is my program rather than theirs"
    );
}

/// A cabinet nobody can write costs the reuse and never the verdict or the run: the compilation proceeds, a payload comes back, and the reason is kept for a caller with somewhere to say it.
///
/// The cabinet is made unwritable by putting a *file* where its directory belongs, which fails for every user rather than only for one who is not root.
#[test]
fn an_unwritable_cabinet_refuses_once_and_stops_nothing() {
    let root = project("unwritable");
    fs::write(root.join(".curios"), "not a directory").unwrap();

    let first = run(&root);
    assert!(!first.reused);
    assert!(
        !first.payload.is_empty(),
        "the compilation is unaffected by a cabinet it cannot write"
    );
    assert!(
        matches!(first.took, Some(Ok(Took::Skipped(_)))),
        "and the reason is answered rather than raised"
    );

    let second = run(&root);
    assert!(
        !second.reused,
        "nothing was filed, so nothing is found — which costs the work and nothing else"
    );
    assert_eq!(
        first.payload, second.payload,
        "and both invocations produce the same program"
    );
}

/// A payload is filed only over a chain a later look-up can derive — never over one with a gap in it.
///
/// **A unit with nothing on disk is the gap, and `RootSource::supplied` is what builds one.** It holds no directory, so `Verdicts::address` declines to address it: the fold compiles it every time and takes it with no place, which leaves `Verdicts::filed` nothing to answer. [`Verdicts::payload_get`] asks `Verdicts::chain`, which refuses that unit outright, so a payload filed over it would be found by no invocation and written again by each.
///
/// Nothing in this product folds such a unit — the CLI's scope is disk-backed throughout — but the constructor is public API and the two halves must not be able to disagree about what the chain is. The assertion is on the cabinet's own shape rather than on a reuse verdict, because the failure it guards against produces no wrong answer to assert against: it produces a write.
#[test]
fn a_payload_is_not_filed_over_a_chain_with_a_gap() {
    let root = project("gapped");
    write(&root, "supplied.crs", &library("supplied"));

    let mut supplied = RootSource::supplied();
    supplied.insert_root(
        "supplied",
        RootKind::Ordinary,
        read_module(root.join("supplied.crs")).expect("the supplied module parses"),
    );

    let gapped = invoke_over(&root, None, vec![supplied], None, ENGINE);
    assert!(!gapped.reused, "nothing is stored for the first invocation");
    assert_eq!(
        filed(&root),
        0,
        "the fold placed nothing for the supplied unit, so there is no chain to file a payload under"
    );
    assert_eq!(
        gapped.took.expect("a payload was handed over").ok(),
        Some(Took::Skipped(AFTER_UNPLACED.to_string())),
        "and the filing answers why it filed nothing"
    );

    // The guard refuses a gap rather than refusing everything.
    let plain = run(&root);
    assert!(
        !plain.reused,
        "and the gapped invocation left nothing to reuse"
    );
    assert_eq!(filed(&root), 1, "a chain with no gap in it still files");
    assert_eq!(
        plain.took.expect("a payload was handed over").ok(),
        Some(Took::Stored)
    );
}
