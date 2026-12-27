//! Lowering a source to core and reading the result back: the harness every case in these suites asserts through.

use {
    super::lower_unit,
    crate::{test_support::*, *},
    curios_common::{Mount, Qualifier, Source, SyntaxRegistry, test_support::*},
    curios_surface::{
        Anchors, Entrypoint, Lint, Lowered, LoweredSort, Minted, Node, Rewrite, SortKey, SortPlace,
        Transient, binder_lints,
    },
    std::{
        cell::RefCell,
        collections::{BTreeMap, BTreeSet, HashSet},
        fs,
        path::Path,
        ptr,
        rc::Rc,
    },
};

/// The registry the lowering's suites lower through ([`curios_common::test_support::SYNTAX`]), and not the crate's own, whose names `/std` declares.
pub fn syntax() -> &'static SyntaxRegistry {
    &curios_common::test_support::SYNTAX
}

/// A top-level definition's identity, from the path a test writes. Fixture-only — production code carries the `Qualifier` from resolution instead of recovering it from a spelling.
pub fn global_name(path: &str) -> curios_core::Global {
    curios_core::Global::Authored(Qualifier::from(path.trim_start_matches('/').split('/')))
}

/// What a fixture's entry resolves through: no filesystem, and the entry tested, so its tests are lowered as a question lowers a subject's. What a build passes over is held by a test of its own.
pub fn fixture_loader() -> RootSource {
    RootSource::none().tested()
}

/// The lints of `src` lowered alone, each as `kind: message`, in reading order: the lowering's own — an import nothing resolved through, a declaration nothing reaches — and what the sites it found no written name reads come to where no proof read one and no site's class is known, as a declaration nothing elaborated would be filed with.
pub fn lints(src: &str) -> Vec<String> {
    reported(&src.parse().unwrap(), worded)
}

/// The lints of `src`, as [`lints`] words them, beside `unread` items its parser could not read, each left where it stands.
pub fn lints_beside(unread: usize, src: &str) -> Vec<String> {
    let entrypoint = Entrypoint::parse(&Source::inline(src)).unwrap();
    let text = lowered_text(&entrypoint);
    assert_eq!(text.broken().items.len(), unread, "{:?}", text.broken());

    reported(&entrypoint, worded)
}

/// A lint as `kind: message`.
fn worded(lint: &Lint, _: &Anchors) -> String {
    format!("{}: {}", lint.kind.name(), lint.report(&[]).message())
}

/// What each lint of `src` underlines, in the order of [`lints`].
pub fn underlined(src: &str) -> Vec<String> {
    reported(&src.parse().unwrap(), |lint, anchors| {
        let extent = lint.at.expect("a lint over a written `let` has a place");
        let span = anchors
            .resolve(&extent)
            .expect("the place is in the text lowered");
        span.source.text()[span.start..span.end].to_string()
    })
}

/// The unit `entrypoint` is lowered into alone.
fn lowered_text(entrypoint: &Entrypoint) -> PreparedText {
    into_core_unit(
        &UnitSource::entry(entrypoint, &fixture_loader()),
        &[],
        syntax(),
        None,
    )
    .unwrap()
}

/// What `say` makes of each lint of `entrypoint` lowered alone, in reading order.
fn reported(entrypoint: &Entrypoint, say: impl Fn(&Lint, &Anchors) -> String) -> Vec<String> {
    let text = lowered_text(entrypoint);
    // A declaration's names share what it minted, so each entry is read once.
    let minted = text.minted();
    let mut read = HashSet::new();
    let unread = minted
        .each()
        .filter(|(_, mints)| read.insert(ptr::from_ref(*mints)))
        .flat_map(|(_, mints)| &mints.unread)
        .chain(&minted.entry.unread);
    let binders = binder_lints(
        unread,
        &BTreeSet::new(),
        // Whether what follows a `let` reads a case it takes is elaboration's to say.
        |site| matches!(site, curios_core::Unread::Let { cases, .. } if !cases.is_empty()),
        |_| false,
        |_| None,
        |_| false,
    );

    Lint::ordered(
        text.lints().iter().cloned().chain(binders).collect(),
        text.anchors(),
    )
    .iter()
    .map(|lint| say(lint, text.anchors()))
    .collect()
}

/// The entry's body as the lowering writes it, the module it closes over left aside.
pub fn run(src: &str) -> Lowered {
    let (program, _, _) = into_core(
        &src.parse::<Entrypoint>().unwrap(),
        &fixture_loader(),
        syntax(),
    )
    .unwrap();

    program.entrypoint.body
}

/// What `src` lowers to as a suite reads it: each definition's name, type and body in the module's order, beside the entry's body.
pub fn lowered(src: &str) -> (Vec<Stated>, Lowered) {
    let (program, _, _) = into_core(
        &src.parse::<Entrypoint>().unwrap(),
        &fixture_loader(),
        syntax(),
    )
    .unwrap();
    let definitions = program
        .definitions
        .items
        .iter()
        .flat_map(curios_core::Item::definitions)
        .map(|definition| (definition.name, definition.type_, definition.body))
        .collect();

    (definitions, program.entrypoint.body)
}

/// A definition as [`lowered`] reads it: its name, its type and its body.
pub type Stated = (curios_core::Global, Lowered, Lowered);

pub fn lowered_definitions(src: &str) -> curios_core::Definitions<Lowered> {
    let (program, _, _) = into_core(
        &src.parse::<Entrypoint>().unwrap(),
        &fixture_loader(),
        syntax(),
    )
    .unwrap();

    program.definitions
}

/// The members of the one item `src` lowers to, where it is a recursive group whose bodies name no declaration but its own members: `None` where it is anything else.
pub fn closed_group(src: &str) -> Option<Vec<String>> {
    let definitions = lowered_definitions(src);
    let [curios_core::Item::Rec(group)] = &definitions.items.iter().collect::<Vec<_>>()[..] else {
        return None;
    };
    let definitions = group.definitions();
    let members = definitions
        .iter()
        .map(|definition| definition.name)
        .collect::<BTreeSet<_>>();

    definitions
        .iter()
        .all(|definition| {
            curios_core::Bound::mentions(&definition.body)
                .iter()
                .all(|name| {
                    name.as_declaration()
                        .is_some_and(|name| members.contains(name))
                })
        })
        .then(|| {
            definitions
                .iter()
                .map(|definition| definition.name.faithful().to_string())
                .collect()
        })
}

/// A `Type` written in a top-level declaration's body or a type no parameter states, the `key`th sort of its declaration, as lowering writes it.
pub fn written_type(key: usize) -> Lowered {
    Lowered::lowered_sort(LoweredSort {
        key: SortKey(key),
        form: curios_core::SortForm::Type,
        role: curios_core::UniverseRole::Flexible,
        written: Some(SortPlace::TopLevel),
    })
}

/// Each sort lowering wrote in what `walk` walks with the visit it is handed, by key.
pub fn sorts_in(walk: impl FnOnce(&mut Noting)) -> Vec<LoweredSort> {
    let sorts = Rc::new(RefCell::new(BTreeMap::new()));
    let noted = Rc::clone(&sorts);
    let mut visit: Noting = Rewrite::new(move |term: &Lowered| {
        if let Node::Transient(Transient::Sort(sort)) = &**term {
            noted.borrow_mut().insert(sort.key, sort.clone());
        }
        None
    });
    walk(&mut visit);

    sorts.take().into_values().collect()
}

/// The visit [`sorts_in`] hands its walk: one that notes each node and rewrites none.
pub type Noting = Rewrite<'static>;

/// What stops `src` compiling, as its lowering knows it: the refusal it raised, or, where it raised none, every name it filed as resolving to nothing, each as elaboration reports it of the declaration that wrote it. A name written in a declaration refuses that declaration and not the lowering, so a fixture about a name reads both.
pub fn run_err(src: &str) -> String {
    let entrypoint = src.parse::<Entrypoint>().unwrap();
    let loader = fixture_loader();

    match super::into_core_unit(
        &super::UnitSource::entry(&entrypoint, &loader),
        &[],
        syntax(),
        None,
    ) {
        Err(unlowered) => unlowered.error.to_string(),
        Ok(unit) => unresolved(unit.minted()).expect_err("the source lowers, every name resolved"),
    }
}

// A refusal the lowering raised, rendered as the reader sees it: the block, with its pane where the error was placed.
pub fn run_err_report(src: &str) -> String {
    into_core(
        &src.parse::<Entrypoint>().unwrap(),
        &fixture_loader(),
        syntax(),
    )
    .unwrap_err()
    .format()
}

/// A directory of its own, removed however the test that holds it ends.
pub fn temp_dir(name: &str) -> Temporary {
    Temporary::new("into-core", name)
}

pub fn write_module(base: &Path, path: &str, source: &str) {
    let path = base.join(path);
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, source).unwrap();
}

/// What [`into_core`] lowers an entry to: the program, the counters its lowering minted from and the prefixes its unit claims.
pub type LoweredFixture = (curios_core::Program<Lowered>, Rc<Minted>, Vec<Mount>);

/// Lower a whole [`Entrypoint`] with nothing in scope, as `curios-module`'s own stage tests do.
pub fn into_core(
    entrypoint: &Entrypoint,
    loader: &RootSource,
    syntax: &SyntaxRegistry,
) -> Result<LoweredFixture, Error> {
    let (unit, entry) = lower_unit(&UnitSource::entry(entrypoint, loader), &[], syntax, None)
        .map_err(|unlowered| unlowered.error)?;
    let minted = Rc::clone(unit.minted());

    Ok((
        curios_core::Program {
            definitions: unit.core,
            entrypoint: entry.expect("an entry source's parse holds its final term"),
        },
        minted,
        unit.mounts,
    ))
}
