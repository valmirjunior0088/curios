//! Compiling a program or a unit, whole or short of a stage, and reading the answer back: the harness these suites assert through.

use {
    crate::{compile::test_support::*, test_support::*, *},
    curios_archive::Bytes,
    curios_common::{Blob, Digest, Report, RootKind, test_support::*},
    curios_core::{DEFAULT_BUDGET, Declarations, Enter, Item, Nominal, Places, Term, Variance},
    curios_elab::DEMAND_VOID,
    curios_erase::{Erasures, certified_units, erase_program},
    curios_lower::UnitSource,
    curios_prelude::with_prelude,
    curios_profile::{Recorded, test_support::Capture, trace},
    curios_surface::{Entrypoint, LintKind, RootSource, SYNTAX},
    curios_unit::{Indexed, Pack, Predecessors, Rechecked, Unit, packed},
    std::{
        cell::{Cell, RefCell},
        collections::{BTreeMap, BTreeSet},
        fs, io,
        rc::Rc,
    },
};

/// A cache as a session is one: it never hits, keeps the last unit it was handed, and offers it as the baseline of the next compile, and it counts what it was asked.
#[derive(Default)]
pub struct Keeping {
    pub kept: RefCell<Option<Unit>>,
    pub asked: Cell<usize>,
}

impl Cache for Keeping {
    fn get(&self, _: &UnitSource<'_>) -> Option<Unit> {
        self.asked.set(self.asked.get() + 1);
        None
    }

    fn baseline(&self, _: &UnitSource<'_>, _: Option<&Unit>) -> Option<Earlier> {
        self.kept.borrow().clone().map(|unit| Earlier {
            unit,
            after: After::Scope,
            candidates: None,
        })
    }

    fn put(&self, _: &UnitSource<'_>, unit: &Unit) -> io::Result<Took> {
        *self.kept.borrow_mut() = Some(unit.clone());
        Ok(Took::Stored)
    }
}

/// What checking the program `source` decides against the prelude, its declarations taken from `cache` and handed to it: its lints, and its verdict.
pub fn checked_through(source: &str, cache: &dyn Cache) -> Checked {
    checked(source, &[], Some(cache))
}

/// What checking the program `source` decides against the prelude and then `units`, each of which it may name.
pub fn checked_after(source: &str, units: &[&Unit]) -> Checked {
    checked(source, units, None)
}

fn checked(source: &str, units: &[&Unit], cache: Option<&dyn Cache>) -> Checked {
    let entrypoint = entrypoint_of(source);

    with_prelude(|prelude| {
        let scope = prelude.iter().chain(units).copied().collect::<Vec<_>>();

        check_entrypoint(
            &Judging::default(),
            Predecessors::over(&scope),
            &SYNTAX,
            &UnitSource::entry(&entrypoint, &RootSource::none()),
            cache,
            EntryTail::Program,
            Told {
                observe: &mut |_: Stage<'_>| {},
                read: None,
                elaborated: None,
                progress: &mut |_| {},
            },
        )
    })
    .expect("the program lowers")
}

/// A fixture's entrypoint. Every fixture is a program, so its final term describes doing something and yielding nothing: one whose subject is a term binds it in a `let` at the type under test and closes with `Io/pure(())`.
pub fn entrypoint_of(source: &str) -> Entrypoint {
    source.parse::<Entrypoint>().unwrap()
}

pub fn compile(source: &str) -> Result<curios_wasm::Module, String> {
    let entrypoint = entrypoint_of(source);

    compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |_| {},
    )
    .map(|(module, _foreigns)| module)
    .map_err(String::from)
}

pub fn compile_printed_stages(source: &str) -> Result<(String, String), String> {
    let entrypoint = entrypoint_of(source);
    let mut anf = String::new();
    let mut cps = String::new();

    compile_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none(),
        |stage| match stage {
            Stage::Anf(stage) => anf = format!("{stage}"),
            Stage::Cps(stage) => cps = format!("{stage}"),
            _ => {}
        },
    )?;

    Ok((anf, cps))
}

/// Whether a report spells a metavariable by its id — `?2659` — which no report should.
pub fn mentions_metavar_id(report: &str) -> bool {
    report
        .chars()
        .zip(report.chars().skip(1))
        .any(|(a, b)| a == '?' && b.is_ascii_digit())
}

// --- Short of the whole compile -------------------------------------------

pub fn typecheck(source: &str) -> Result<(), String> {
    let entrypoint = entrypoint_of(source);
    with_prelude(|prelude| {
        elaborate_and_zonk(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &entrypoint,
            &RootSource::none(),
            crate::EntryTail::Program,
            &mut |_| {},
        )
    })
    .map(|_| ())
    .map_err(String::from)
}

/// Elaborate `source` to its meta-free Core program and erase it as `compile_entrypoint` does — the program's own items erased over the archived prelude's erased forms and linked with what they reach — short of marking its functions' termination flags, which takes the certifier's records and is done as the program is linked (`mark_total`).
///
/// Over the archive rather than erased fresh: a compiled module carries the entry's own items alone, so a from-scratch erasure of it would leave every prelude name unbound. It is also the path production takes, so what these tests exercise is what actually runs; erasing the prelude fresh is `erase_unit`'s job at archive-build time, where a failure panics the build.
pub fn erase_to_anf(source: &str) -> curios_anf::Module {
    let entrypoint = entrypoint_of(source);
    let program = with_prelude(|prelude| {
        elaborate_and_zonk(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &entrypoint,
            &RootSource::none(),
            crate::EntryTail::Program,
            &mut |_| {},
        )
    })
    .unwrap();
    with_prelude(|prelude| {
        let predecessors = Predecessors::over(prelude);
        let globals = crate::globals(predecessors);
        let (rechecked, lender) =
            curios_unit::certify_program(&program, DEFAULT_BUDGET, None, &globals);
        let Rechecked::Accepted(program) = rechecked else {
            panic!(
                "the elaborated program is certified: {:?}",
                rechecked.refusals()
            );
        };
        let places = Places::of(&program.as_program().declarations);
        erase_program(
            (&lender, DEFAULT_BUDGET),
            Erasures::of(
                &certified_units(&predecessors.filed()),
                &predecessors.erased(),
            ),
            (&program.filed(&places), &program.closed()),
            None,
            SYNTAX,
        )
    })
    .expect("the elaborated program erases into a verified erased module")
    .into_module()
}

// --- The unit boundary ----------------------------------------------------

/// Compile `sources` as units in order, then `entrypoint` as the entry against all of them.
pub fn compile_with_units(
    sources: &[(&str, &str)],
    entrypoint: &str,
) -> Result<curios_wasm::Module, String> {
    compile_with_units_observed(sources, entrypoint, &mut |_| {})
}

/// The erased program `entrypoint` links over `sources`, compiled as units in order, as `wonder --stage anf` prints it.
pub fn anf_with_units(sources: &[(&str, &str)], entrypoint: &str) -> String {
    let mut printed = None;
    compile_with_units_observed(sources, entrypoint, &mut |stage| {
        if let Stage::Anf(module) = stage {
            printed = Some(module.to_string());
        }
    })
    .expect("the program compiles");

    printed.expect("the pipeline observes the erased program")
}

/// [`compile_with_units`], each stage of the entry's compilation handed to `observe`.
fn compile_with_units_observed(
    sources: &[(&str, &str)],
    entrypoint: &str,
    observe: &mut dyn FnMut(Stage<'_>),
) -> Result<curios_wasm::Module, String> {
    let parsed = sources
        .iter()
        .map(|(prefix, source)| {
            let mut modules = curios_surface::RootSource::supplied();
            modules.insert_root(
                prefix,
                RootKind::Ordinary,
                source
                    .parse::<curios_surface::Module>()
                    .expect("a unit parses"),
            );
            modules
        })
        .collect::<Vec<_>>();
    let entry = entrypoint_of(entrypoint);

    with_prelude(|prelude| {
        let sources = parsed
            .iter()
            .map(|modules| (curios_lower::UnitSource::mounted(modules), None))
            .collect::<Vec<_>>();
        let produced = compile_units(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &sources,
            None,
            &mut |_| {},
        )?;
        let predecessors = prelude
            .iter()
            .copied()
            .chain(produced.iter())
            .collect::<Vec<_>>();

        compile_entrypoint(
            &Judging::default(),
            Predecessors::over(&predecessors),
            &SYNTAX,
            &UnitSource::entry(&entry, &RootSource::none()),
            None,
            EntryTail::Program,
            Told {
                observe,
                read: None,
                elaborated: None,
                progress: &mut |_| {},
            },
        )
        .map(TestProgram::built)
        .map(|(module, _foreigns)| module)
    })
    .map_err(String::from)
}

// --- A unit over a baseline ------------------------------------------------

/// `source` as the modules of a unit mounted at `prefix`, supplied already parsed.
pub fn mounted(prefix: &str, source: &str) -> RootSource {
    let mut modules = RootSource::supplied();
    modules.insert_root(
        prefix,
        RootKind::Ordinary,
        source
            .parse::<curios_surface::Module>()
            .expect("a unit parses"),
    );

    modules
}

/// `source` written to a file and mounted at `prefix`, so it is read the way the compiler reads any module — the parser resynchronizing past an item it cannot read.
///
/// [`mounted`] is the strict `FromStr` spelling, which refuses such a text whole: right for a fixture written to compile, where a typo should fail at the fixture rather than as a diagnostic about a program nobody wrote, and wrong for one written *not* to. The guard comes back with the source because the file has to outlive every read of it.
pub fn written(prefix: &str, source: &str) -> (Temporary, RootSource) {
    let directory = Temporary::new("pipeline", prefix);
    fs::create_dir_all(&*directory).expect("a fixture directory");
    fs::write(directory.join("lib.crs"), source).expect("a fixture is written");

    let modules = read_from(prefix, &directory);

    (directory, modules)
}

/// `files` written under a directory of their own, named for the fixture, and mounted as `/lib` with `lib.crs` its header: a unit of several files, each read as the compiler reads any.
pub fn written_files(name: &str, files: &[(&str, &str)]) -> (Temporary, RootSource) {
    let directory = Temporary::new("pipeline", name);
    fs::create_dir_all(&*directory).expect("a fixture directory");
    for (file, source) in files {
        fs::write(directory.join(file), source).expect("a fixture is written");
    }

    let modules = read_from("lib", &directory);

    (directory, modules)
}

/// The unit mounted at `prefix` as the files under `directory` hold it now: what a fixture reads again once it has rewritten one.
pub fn read_from(prefix: &str, directory: &Temporary) -> RootSource {
    RootSource::mounted(
        prefix,
        RootKind::Ordinary,
        directory.join("lib.crs"),
        directory.to_path_buf(),
    )
}

/// `source` compiled whole as the unit `/lib`, against the prelude.
pub fn unit_of(source: &str) -> Unit {
    compile_modules(&mounted("lib", source)).expect("the unit compiles")
}

/// Every lint of a unit, decided where it was made, each as `kind: message`.
pub fn lints_of(unit: &Unit) -> Vec<String> {
    unit.lints()
        .iter()
        .map(|lint| format!("{}: {}", lint.kind.name(), lint.report(&[]).message()))
        .collect()
}

/// Where each of a unit's lints of `kind` stands, as a line and a column of its text.
pub fn placed_lints(unit: &Unit, kind: LintKind) -> Vec<(usize, usize)> {
    let anchors = unit
        .text()
        .expect("a program's unit holds its lowering")
        .anchors();
    unit.lints()
        .iter()
        .filter(|lint| lint.kind == kind)
        .map(|lint| {
            lint.report(&[anchors])
                .span()
                .expect("a lint is placed")
                .line_column()
        })
        .collect()
}

/// The binders a unit's `unused-binder` lints name, once elaboration has credited them.
pub fn unused_binders(unit: &Unit) -> Vec<String> {
    unit.lints()
        .iter()
        .filter(|lint| lint.kind == LintKind::UnusedBinder)
        .map(|lint| lint.report(&[]).message())
        .collect()
}

/// `source` compiled as the unit `/lib` over `baseline`, against the prelude.
pub fn recompile_over(source: &str, baseline: &Unit) -> Result<Unit, String> {
    recompile_modules(&mounted("lib", source), baseline)
}

/// `source` compiled whole as the unit at `prefix`, against the prelude and then `units`, each of which it may name.
pub fn unit_after(prefix: &str, source: &str, units: &[&Unit]) -> Unit {
    with_prelude(|prelude| {
        let scope = prelude.iter().chain(units).copied().collect::<Vec<_>>();

        unit_over(prefix, source, &scope)
    })
}

/// `source` compiled whole as the unit at `prefix`, against `scope` alone, each unit of which it may name.
pub fn unit_over(prefix: &str, source: &str, scope: &[&Unit]) -> Unit {
    let modules = mounted(prefix, source);

    compile_unit(
        &Judging::default(),
        Predecessors::over(scope),
        &SYNTAX,
        &UnitSource::mounted(&modules),
        None,
        &|_| {},
        Telling::default(),
    )
    .map_err(String::from)
    .expect("the unit compiles")
}

/// The unit `stored` is of, restored as a cabinet holds it whose packs no merge has reached: each blob written by the filing `filing` says, so the elaborated items of one filing lie in one run and those of two in two.
pub fn restored_as_filed<F: Ord>(stored: &Indexed, filing: impl Fn(&Digest) -> F) -> Unit {
    let mut filings = BTreeMap::<F, BTreeSet<Digest>>::new();
    for digest in stored.digests() {
        filings.entry(filing(digest)).or_default().insert(*digest);
    }
    let blobs = filings
        .values()
        .flat_map(|filed| {
            stored
                .blobs(|digest| filed.contains(digest))
                .expect("a unit's blobs serialize")
        })
        .collect::<Vec<_>>();
    let pack = Pack::read(Bytes::from(packed(&blobs))).expect("a unit's blobs pack");

    Unit::restored(stored.index(), |digest| pack.get(digest)).expect("a stored unit restores")
}

/// `source` compiled as the unit at `prefix` over `baseline`, against the prelude and then `units`, where `moved` says of each of `units` whether it is other than the one `baseline` was compiled after. The prelude's units are the compiler's own, which no baseline is compiled after another of.
pub fn recompile_after(
    prefix: &str,
    source: &str,
    baseline: &Unit,
    units: &[&Unit],
    moved: &[bool],
) -> Unit {
    let modules = mounted(prefix, source);

    with_prelude(|prelude| {
        let scope = prelude.iter().chain(units).copied().collect::<Vec<_>>();
        let moved = prelude
            .iter()
            .map(|_| false)
            .chain(moved.iter().copied())
            .collect::<Vec<_>>();

        compile_unit(
            &Judging::default(),
            Predecessors::over(&scope),
            &SYNTAX,
            &UnitSource::mounted(&modules),
            Some(Over {
                baseline,
                moved: &moved,
                candidates: None,
            }),
            &|_| {},
            Telling::default(),
        )
    })
    .map_err(String::from)
    .expect("the unit compiles over its baseline")
}

/// A whole compile of modules already supplied, handing back what it said rather than expecting it to compile — which is what a fixture written *not* to compile needs, and what lets its answer be held against the recompile's.
pub fn compile_modules(modules: &RootSource) -> Result<Unit, String> {
    with_prelude(|prelude| {
        compile_units(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &[(UnitSource::mounted(modules), None)],
            None,
            &mut |_| {},
        )
    })
    .map_err(String::from)
    .map(|mut units| units.pop().expect("one unit was compiled"))
}

/// Every unit `sources` holds, compiled in order against the prelude, each after the ones before it.
pub fn compile_in_order(sources: &[&RootSource]) -> Vec<Unit> {
    compile_each(sources).expect("the units compile")
}

/// [`compile_in_order`], handing back what the first unit that does not compile said: no program is compiled over the units, so a refusal is a unit's own.
pub fn compile_each(sources: &[&RootSource]) -> Result<Vec<Unit>, String> {
    with_prelude(|prelude| {
        compile_units(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &sources
                .iter()
                .map(|modules| (UnitSource::mounted(modules), None))
                .collect::<Vec<_>>(),
            None,
            &mut |_| {},
        )
    })
    .map_err(String::from)
}

/// [`recompile_over`] over modules already supplied; the recompiling half of [`compile_modules`]'s differential.
pub fn recompile_modules(modules: &RootSource, baseline: &Unit) -> Result<Unit, String> {
    with_prelude(|prelude| {
        compile_unit(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &UnitSource::mounted(modules),
            Some(Over {
                baseline,
                moved: &vec![false; prelude.len()],
                candidates: None,
            }),
            &|_| {},
            Telling::default(),
        )
    })
    .map_err(String::from)
}

/// The differential predicate: the two elaborated modules agree item by item in order, and on every registry entry.
pub fn assert_declarations_agree(whole: &Declarations, incremental: &Declarations) {
    assert_eq!(
        whole.items.len(),
        incremental.items.len(),
        "the two compiles hold different item counts"
    );
    for (expected, actual) in whole.items.iter().zip(&incremental.items) {
        assert_eq!(
            expected.describe(),
            actual.describe(),
            "the item order differs"
        );
        assert_eq!(expected, actual, "{} differs", expected.describe());
    }
    assert_eq!(whole.induct_decls(), incremental.induct_decls());
    assert_eq!(whole.struct_decls(), incremental.struct_decls());
    assert_eq!(whole.concepts(), incremental.concepts());
}

/// `unit` stored and restored as [`restored`] restores one, with every record its elaboration filed unreadable: its bytes are no run of traces, so a compile that restored one stops there.
pub fn restored_with_unreadable_records(unit: &Unit) -> Unit {
    restored_unreadable(unit, || {
        unit.traces()
            .declarations()
            .map(|(name, held)| held.digest(name).expect("a record is named"))
            .collect()
    })
}

/// `unit` stored and restored as [`restored`] restores one, with the texts of each of its sources unreadable, where its declarations lie: a compile that restored its anchors stops there.
pub fn restored_with_unreadable_anchors(unit: &Unit) -> Unit {
    restored_unreadable(unit, || {
        unit.anchors()
            .digests()
            .expect("a source's texts are named")
            .into_iter()
            .collect()
    })
}

/// `unit` stored and restored as [`restored`] restores one, with what the declarations of each of its modules minted unreadable: a compile that reads one of them dies of it.
pub fn restored_with_unreadable_mints(unit: &Unit) -> Unit {
    restored_unreadable(unit, || {
        unit.text()
            .expect("a program's unit holds its lowering")
            .minted()
            .digests()
            .expect("what a module minted is named")
            .into_iter()
            .collect()
    })
}

/// `unit` stored and restored as [`restored`] restores one, each blob `unreadable` names holding bytes that are no value of its kind. The names are asked for once the unit is stored, a record being named by what its filing completed it with.
fn restored_unreadable(unit: &Unit, unreadable: impl FnOnce() -> BTreeSet<Digest>) -> Unit {
    let stored = unit.stored().expect("a unit serializes");
    let blobs = stored.blobs(|_| true).expect("a unit's blobs serialize");
    let pack =
        Pack::read(curios_archive::Bytes::from(packed(&blobs))).expect("a unit's blobs pack");
    let unreadable = unreadable();
    assert!(
        !unreadable.is_empty(),
        "the unit stores what is made unreadable"
    );

    Unit::restored(stored.index(), |digest| {
        let blob = pack.get(digest)?;

        Some(match unreadable.contains(digest) {
            true => Blob {
                bytes: curios_archive::Bytes::from(vec![0xff; 8]),
                ..blob
            },
            false => blob,
        })
    })
    .expect("a stored unit restores")
}

/// That `incremental` is filed as `whole` is, and where it is not, the parts and the records the two hold apart ([`stored_apart`]).
pub fn assert_stored_alike(whole: &Unit, incremental: &Unit) {
    if let Some(apart) = stored_apart(whole, incremental) {
        panic!(
            "a unit compiled over a baseline is stored differently, in {:?}, {} of its records named apart, the first {:?}",
            apart.parts,
            apart.records.len(),
            apart
                .records
                .iter()
                .take(8)
                .map(|name| name.faithful().to_string())
                .collect::<Vec<_>>()
        );
    }
}

/// Whether `unit` holds the very allocation `baseline` holds for the body of the `def` named `name`, or for the entry of the declaration named `name` — which nothing but reuse can produce, since every elaboration builds its own terms.
pub fn reuses_body(baseline: &Unit, unit: &Unit, name: &str) -> bool {
    /// What a reuse is told by: a definition's body, or a declaration's entry.
    enum Held {
        Body(Term),
        Entry(Rc<Nominal>),
    }

    let body = |unit: &Unit| {
        unit.core()
            .items
            .iter()
            .find(|item| {
                item.declared_names().first().is_some_and(|declared| {
                    declared
                        .faithful()
                        .to_string()
                        .ends_with(&format!("/{name}"))
                })
            })
            .and_then(|item| match item {
                Item::Def(definition) => Some(Held::Body(definition.body.clone())),
                Item::Nominal(nominals) => Some(Held::Entry(Rc::clone(&nominals.entries()[0].1))),
                Item::Rec(_) | Item::Foreign(_) => None,
            })
            .unwrap_or_else(|| panic!("{name} is a let or a nominal item of the unit"))
    };

    match (body(baseline), body(unit)) {
        (Held::Body(before), Held::Body(after)) => std::ptr::eq(&*before, &*after),
        (Held::Entry(before), Held::Entry(after)) => Rc::ptr_eq(&before, &after),
        _ => false,
    }
}

/// Whether `unit` holds the very allocation `baseline` holds for the lowered body of the `def` named `name`: its lowering was the baseline's, kept, since every lowering builds its own terms.
pub fn keeps_lowered(baseline: &Unit, unit: &Unit, name: &str) -> bool {
    let body = |unit: &Unit| {
        let declared = unit
            .core()
            .items
            .iter()
            .flat_map(Item::declared_names)
            .find(|declared| {
                declared
                    .faithful()
                    .to_string()
                    .ends_with(&format!("/{name}"))
            })
            .unwrap_or_else(|| panic!("{name} is a name of the unit"));

        match unit
            .text()
            .expect("a program's unit holds its lowering")
            .lowered(&declared)
        {
            Some(Item::Def(definition)) => definition.body.clone(),
            _ => panic!("{name} is a `def` of the unit"),
        }
    };
    let (before, after) = (body(baseline), body(unit));

    std::ptr::eq(&*before, &*after)
}

/// The variance vector `unit` carries for the inductive family named `family`.
pub fn carried_variances(unit: &Unit, family: &str) -> Vec<Variance> {
    unit.core()
        .induct_decls()
        .iter()
        .find(|(name, _)| name.faithful().to_string().ends_with(&format!("/{family}")))
        .map(|(_, declaration)| declaration.variances().to_vec())
        .unwrap_or_else(|| panic!("{family} is an inductive family of the unit"))
}

/// Three items: `twice` reaches `double`, and `unrelated` reaches neither.
pub const BASE: &str = "use /std/{Nat}

pub def double(n: Nat) -> Nat => n + n;

pub def twice: Nat = double(2);

pub def unrelated: Nat = 7;
";

/// Where the terms of the definition `unit` calls `name` were written, as `unit`'s own text places them: each position's line with the text it covers, in order and once each.
pub fn placed(unit: &Unit, name: &str) -> Vec<(usize, String)> {
    let definition = unit
        .core()
        .items
        .iter()
        .find_map(|item| match item {
            Item::Def(definition)
                if definition
                    .name
                    .faithful()
                    .to_string()
                    .ends_with(&format!("/{name}")) =>
            {
                Some(definition)
            }
            _ => None,
        })
        .unwrap_or_else(|| panic!("{name} is a `def` of the unit"));
    let mut extents = Vec::new();
    for term in [&definition.type_, &definition.body] {
        term.walk(
            &mut extents,
            |extents, term| {
                extents.extend(term.extent());
                Enter::Descend
            },
            |_, _, _| (),
        );
    }

    let mut placed = extents
        .iter()
        .map(|extent| {
            let span = unit
                .text()
                .expect("a program's unit holds its lowering")
                .anchors()
                .resolve(extent)
                .expect("a declaration of the unit is sited");

            (
                span.line_column().0,
                span.source.text()[span.start..span.end].to_string(),
            )
        })
        .collect::<Vec<_>>();
    placed.sort();
    placed.dedup();

    placed
}

/// `f` names `spin` in an arm no reduction takes, a `false` arm under the literal `true`, which the certifier does not type: what it mentions there is in the totality it is classified at, and no read of `spin` is recorded.
pub const UNTAKEN: &str = "use /std/{Nat}

pub def spin(n: Nat) -> Nat => spin(n);

pub def f: Nat =
    match true
    | true => 1
    | false => spin(0)
    end;

pub def unrelated: Nat = 7;
";

/// Compile `source`, whose every `?` a goal report determines, write each goal's reported solution over the goal's own span, and compile the result. An error names the program as rewritten, so a failure shows the spelling that did not read back.
pub fn reads_back(source: &str) -> Result<(), String> {
    let rewritten = pasted(source)?;
    compile(&rewritten)
        .map(|_| ())
        .map_err(|error| format!("{rewritten}\ndoes not compile:\n{error}"))
}

/// `source` with each goal's reported solution written over the goal's own span.
pub fn pasted(source: &str) -> Result<String, String> {
    let reports = match compile_with_prelude(
        &Judging::default(),
        &entrypoint_of(source),
        &RootSource::none(),
        |_| {},
    ) {
        Err(CompileError::Incomplete(reports)) => reports,
        Err(error) => return Err(format!("the program is refused:\n{error}")),
        Ok(_) => return Err("the program has no goal to read back".to_string()),
    };

    let mut answers = reports
        .iter()
        .map(|report| {
            let span = report.span().expect("a goal report is located");
            assert_eq!(
                span.source.text(),
                source,
                "a goal's span points into the program"
            );
            let answer = solution(report)
                .unwrap_or_else(|| panic!("the goal is determined:\n{}", report.message()));
            (span.start, span.end, answer)
        })
        .collect::<Vec<_>>();

    // Last first, so each splice leaves the offsets of the ones still to come where they were.
    answers.sort_by_key(|(start, _, _)| std::cmp::Reverse(*start));
    let mut rewritten = source.to_string();
    for (start, end, answer) in answers {
        rewritten.replace_range(start..end, &answer);
    }
    Ok(rewritten)
}

/// Whether every goal `source` writes is reported with a term shown as the compiler holds it: a report declines a term no program writes where its reader stands, and says so.
pub fn declined(source: &str) -> bool {
    let Err(CompileError::Incomplete(reports)) = compile_with_prelude(
        &Judging::default(),
        &entrypoint_of(source),
        &RootSource::none(),
        |_| {},
    ) else {
        panic!("the program is refused for its goals alone");
    };

    reports
        .iter()
        .all(|report| report.message().contains("in the compiler's form"))
}

/// What a goal report says the compiler worked out stands at the goal: the term its first line says is inferred, or, where the term is too wide for that line, the `? = …` fact with the lines it breaks onto.
pub fn solution(report: &Report) -> Option<String> {
    let inferred = report
        .headline
        .strip_prefix('`')
        .and_then(|headline| headline.strip_suffix("` inferred"));
    let stated = report
        .facts
        .iter()
        .find_map(|fact| fact.strip_prefix("? = "));

    inferred.or(stated).map(str::to_string)
}

/// A scan that goes bad and stays bad, after the shape of `/std/Str/Valid`'s: `stuck` hands `from_bad` evidence carried along `interrupted` by `Eq/subst`, an instance at a level, whose arguments name `Scan/bad()` both as `interrupted`'s signature writes it and as `from_bad`'s does.
pub const A_BAD_SCAN: &str = "use /std/{Nat, Bool, Eq}
use /std/Bool/{False, Holds}

pub induct Scan: pub Type
| lead()
| bad()
| cont(rem: Nat)
end

pub def step(s: Scan) -> Scan =>
    match s
    | lead() => Scan/lead()
    | bad() => Scan/bad()
    | cont(_) => Scan/bad()
    end;

pub def scan_from(s: Scan, n: Nat) -> Scan =>
    match n
    | 0 => s
    | m + 1 => scan_from(step(s), m)
    end;

pub def at_lead(s: Scan) -> Bool =>
    match s
    | lead() => true
    | _ => false
    end;

pub def from(s: Scan, n: Nat) -> Prop => Holds(at_lead(scan_from(s, n)));

pub def from_bad(@n: Nat, w: from(Scan/bad(), n)) -> False =>
    match n
    | 0 => match w end
    | m + 1 => from_bad(@m, w)
    end;

pub def interrupted(r: Nat) -> Eq()(step(Scan/cont(r)), Scan/bad()) => Eq/refl();

pub def stuck(r: Nat, n: Nat, d: from(step(Scan/cont(r)), n)) -> False =>
    from_bad(@n, Eq/subst((sc: Scan) => from(sc, n), interrupted(r), d));
";

/// What `compile` answers, beside the attempts a need made void while it ran: the elaborator's samples of them ([`DEMAND_VOID`]), counted.
pub fn with_voids<T>(compile: impl FnOnce() -> T) -> (T, usize) {
    let (answer, voids, _) = with_voids_and("", compile);

    (answer, voids)
}

/// [`with_voids`], beside how often the span `named` was opened meanwhile.
pub fn with_voids_and<T>(named: &str, compile: impl FnOnce() -> T) -> (T, usize, usize) {
    let capture = Capture::default();
    let answer = trace(capture.clone(), Recorded::Costs(&[]), compile);
    let timeline = capture.timeline();

    (
        answer,
        timeline.observed(DEMAND_VOID).count(),
        timeline.named(named).count(),
    )
}
