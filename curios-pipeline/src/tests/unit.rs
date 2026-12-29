//! Mounts and prefixes across compilation units, the orphan rule that fires between them, and the bytes a unit stores whatever came before it and whichever compilation made it.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_common::{Authored, Qualifier, fill},
    curios_core::{Declarations, Global, Subterm, Totality},
    curios_lower::PreparedText,
    curios_prelude::with_prelude,
    curios_surface::{RootSource, spell},
    curios_unit::Unit,
    std::{
        collections::BTreeSet,
        panic::{AssertUnwindSafe, catch_unwind},
        rc::Rc,
    },
};

/// Two ordinary units mounting one prefix is refused where the registry knows both, naming the prefix.
#[test]
fn two_units_claiming_one_prefix_is_diagnosed() {
    let error = compile_with_units(
        &[
            ("dup", "pub def a : /std/Nat = 1;"),
            ("dup", "pub def b : /std/Nat = 2;"),
        ],
        "0",
    )
    .expect_err("one prefix cannot belong to two units");

    assert!(
        error.contains("dup") && error.contains("exactly one unit"),
        "unexpected error: {error}"
    );
}

/// A unit mounted at `/lib` and an entry declaring its own `mod lib` are the same collision seen from the other side, and the entry loses: the mount was there first.
///
/// This is also what keeps `ffi` import names disjoint. A row's name is its declaration's fully qualified name, so `/lib/…` from a mounted unit and `/lib/…` from an entry module are the one shape that could collide in a namespace neither owns — and it is refused here rather than at the link.
#[test]
fn an_entry_module_colliding_with_a_mount_is_diagnosed() {
    let error = compile_with_units(
        &[("lib", "pub def a : /std/Nat = 1;")],
        "mod lib {\n    pub def b : /std/Nat = 2;\n}\n/std/print(/std/Nat/to_str(0))",
    )
    .expect_err("an entry cannot declare a module a unit already mounts");

    assert!(error.contains("lib"), "unexpected error: {error}");
}

/// A mount wins over the entry's empty prefix, which is the whole of what longest match decides, a prefix being one segment: `/json/answer` is the mounted unit's, not a name the entry failed to declare.
#[test]
fn a_mount_wins_over_the_entrys_empty_prefix() {
    compile_with_units(
        &[("json", "pub def answer : /std/Nat = 42;")],
        "/std/print(/std/Nat/to_str(/json/answer))",
    )
    .expect("a mounted prefix resolves");
}

/// A type at a program's root may take the name of a root the program cannot reach, the compiler's own, and is seen by the program all the same: who sees a declaration is told by the module it stands in, where its own path is that root's prefix.
#[test]
fn a_type_named_as_the_compilers_root_is_seen_by_its_program() {
    compile_with_units(
        &[],
        "struct sys: pub Type { n: /std/Nat }\ndef read(s: sys) -> /std/Nat => s.n;\n/std/print(/std/Nat/to_str(read(sys { n = 3 })))",
    )
    .expect("a program sees its own type");
}

/// Two mounted units are both reachable from one entry: the compilation root holds a child per mount, so neither shadows the other and the second does not replace the first.
#[test]
fn two_mounts_are_both_reachable() {
    compile_with_units(
        &[
            ("json", "pub def a : /std/Nat = 1;"),
            ("http", "pub def b : /std/Nat = 2;"),
        ],
        "/std/print(/std/Nat/to_str(/std/Nat/add(/json/a, /http/b)))",
    )
    .expect("two mounted packages");
}

/// An entry's `mod json` beside a mount at `/json` makes `/json/a` two answers, so the claim is refused naming both claimants. A prefix is one segment, so this is the only shape a collision has — but it is still decided here rather than surfacing later as an ordinary duplicate declaration, which would name the label without naming what else claimed it.
#[test]
fn a_prefix_claimed_twice_is_refused() {
    let error = compile_with_units(
        &[("json", "pub def a : /std/Nat = 1;")],
        "mod json {\n    pub def b : /std/Nat = 2;\n}\n/std/print(/std/Nat/to_str(0))",
    )
    .expect_err("an entry cannot declare a module a mount already claims");

    assert!(
        error.contains("mod json") && error.contains("/json"),
        "unexpected error: {error}"
    );
}

/// A unit's names resolve from the entry, which is the whole point of mounting one.
#[test]
fn an_entry_reaches_a_mounted_units_public_name() {
    compile_with_units(
        &[("lib", "pub def answer : /std/Nat = 42;")],
        "/std/print(/std/Nat/to_str(/lib/answer))",
    )
    .expect("a mounted unit's public name resolves from the entry");
}

/// The unit boundary **is** semantic, and this pair is what says so.
///
/// A witness declared in ordinary unit `A` for a concept declared in ordinary unit `B` over a type declared in ordinary unit `C` is an orphan: no unit involved owns the pair, and two unrelated authors could otherwise each `satisfy` it and collide unfixably once both are linked. Written as modules of one unit the same three declarations are accepted, because one unit owns all of them.
///
/// Either half alone proves nothing. The refusal could come from a malformed fixture; the acceptance could come from a rule that never runs. Only together do they say the boundary is where coherence is enforced.
#[test]
fn the_orphan_rule_fires_across_units_and_not_across_modules() {
    let concept = "pub concept Show(A: Type): pub Type {\n    show(A) -> /std/Nat,\n}";
    let type_ = "pub struct Widget: pub Type {\n    tag: /std/Nat,\n}";
    let witness = "satisfy /b/Show(/c/Widget) {\n    show = (w) => 0,\n}";

    let across = compile_with_units(
        &[("b", concept), ("c", type_), ("a", witness)],
        "/std/print(/std/Nat/to_str(0))",
    )
    .expect_err("a third unit may not satisfy another's concept at another's type");
    assert!(
        across.contains("orphan"),
        "expected an orphan refusal, got: {across}"
    );

    // The control. One unit owning all three is the sanctioned shape, and it must still compile — otherwise the refusal above would only show that the fixture is broken.
    let together = fill!(
        "pub mod b {\n${concept}\n}\npub mod c {\n${type_}\n}\npub mod a {\nsatisfy /one/b/Show(/one/c/Widget) {\n    show = (w) => 0,\n}\n}",
        concept,
        type_
    );
    compile_with_units(&[("one", &together)], "/std/print(/std/Nat/to_str(0))")
        .expect("one unit may satisfy its own concept at its own type");
}

/// A value whose own initializer reads it is refused in the unit that declares it, where that unit is compiled, though nothing in it reads the value: what another unit may read of it is asked by nothing, so no program linked from the unit is left to be refused for it.
///
/// The control is the same unit with the value reading nothing: a refusal that fired for it would be the fixture's.
#[test]
fn a_unit_declaring_a_self_reading_value_is_refused_where_it_is_compiled() {
    let knot = mounted("knot", "pub def xs : /std/Nat = /std/Nat/add(xs, 1);");
    let plain = mounted("knot", "pub def xs : /std/Nat = /std/Nat/add(1, 1);");

    let refusal = compile_each(&[&knot])
        .err()
        .expect("a unit may not declare a value that reads itself");
    assert!(
        refusal.contains("evaluates itself"),
        "expected the recursion rule's refusal, got: {refusal}"
    );
    assert!(
        refusal.contains("`knot/xs` is declared here"),
        "expected a note at the value's name, got: {refusal}"
    );
    assert!(
        refusal.contains("pub def xs : /std/Nat = /std/Nat/add(xs, 1);"),
        "expected the refusal framed at the value's own line, got: {refusal}"
    );

    compile_each(&[&plain]).expect("a unit whose value reads nothing of itself compiles");
}

/// A unit's stored bytes do not change with what was compiled before it.
///
/// `/lib` is compiled twice: with only the prelude beneath it, and after `/pre`, which mints binders and universe metavariables of its own. Nothing a unit mints resumes above a predecessor's count, so the lowered and the elaborated module serialize to the same bytes either way, and the lowering hands elaboration the same counts; and an item erases into a fragment of its own, so its erased forms do too. What legitimately moves is left out: the spellings a unit may write for its scope's names, which are its scope's interface.
#[test]
fn a_units_stored_bytes_do_not_depend_on_what_was_compiled_before_it() {
    let pre = mounted(
        "pre",
        "pub def pick(@A: Type, a: A) -> A => a;\npub def one: /std/Nat = pick(1);",
    );
    let lib = mounted(
        "lib",
        "pub def same(@A: Type, a: A) -> A => a;\npub def three: /std/Nat = same(3);",
    );
    let last = |sources: &[&RootSource]| {
        compile_in_order(sources)
            .pop()
            .expect("a unit was compiled")
    };
    let alone = last(&[&lib]);
    let after = last(&[&pre, &lib]);
    let bytes = |declarations: &Declarations| {
        curios_archive::to_bytes(declarations)
            .expect("a module serializes")
            .to_vec()
    };
    let lowered = |unit: &Unit| {
        let text = unit.text().expect("a program's unit holds its lowering");

        curios_archive::to_bytes(text.core())
            .expect("a lowered module serializes")
            .to_vec()
    };

    assert!(
        lowered(&alone) == lowered(&after),
        "the lowered module moved with its predecessors"
    );
    assert!(
        bytes(alone.core()) == bytes(after.core()),
        "the elaborated module moved with its predecessors"
    );
    assert_eq!(
        alone
            .text()
            .expect("a program's unit holds its lowering")
            .minted(),
        after
            .text()
            .expect("a program's unit holds its lowering")
            .minted()
    );
    assert!(
        curios_archive::to_bytes(alone.erased()).expect("an erased unit serializes")[..]
            == curios_archive::to_bytes(after.erased()).expect("an erased unit serializes")[..],
        "the erased forms moved with its predecessors"
    );
}

/// An index's lists, read with no unit decoded and no blob found, name every blob its unit stores and no other: what a cabinet holds a candidate to.
#[test]
fn an_index_names_every_blob_its_unit_stores() {
    let lib = mounted(
        "lib",
        "pub def same(@A: Type, a: A) -> A => a;\npub def three: /std/Nat = same(3);",
    );
    let unit = compile_in_order(&[&lib])
        .pop()
        .expect("a unit was compiled");
    let stored = unit.stored().expect("a unit serializes");

    assert_eq!(
        Unit::named(stored.index()).expect("a unit's index"),
        stored.digests().copied().collect::<BTreeSet<_>>()
    );
}

/// The texts of the prelude's roots and then of `earlier`: what a unit compiled after them was lowered against.
fn scope_of<'a>(prelude: &[&'a Unit], earlier: &'a [Unit]) -> Vec<&'a PreparedText> {
    let prelude = prelude
        .iter()
        .map(|root| root.text().expect("a program's unit holds its lowering"));

    prelude
        .chain(
            earlier
                .iter()
                .map(|unit| unit.text().expect("a program's unit holds its lowering")),
        )
        .collect()
}

/// The paths a unit gives its names are listed once for the unit, and every report over it reads the one list: two units compiled after `/lib` are handed the very table the first of them to ask had made.
#[test]
fn a_units_paths_are_listed_once_for_every_report_over_it() {
    let lib = mounted("lib", "pub def x: /std/Nat = 1;");
    let one = mounted("one", "pub def a: /std/Nat = /lib/x;");
    let two = mounted("two", "pub def b: /std/Nat = /lib/x;");
    let units = compile_in_order(&[&lib, &one, &two]);

    with_prelude(|prelude| {
        let first = units[1]
            .text()
            .expect("a program's unit holds its lowering")
            .spellings(&scope_of(prelude, &units[..1]));
        let second = units[2]
            .text()
            .expect("a program's unit holds its lowering")
            .spellings(&scope_of(prelude, &units[..2]));

        for place in 0..=prelude.len() {
            assert!(
                Rc::ptr_eq(&first.units[place].paths, &second.units[place].paths),
                "the unit at {place} listed its paths again for a second reader"
            );
        }
    });
}

/// A name one unit declares and a later one exports is written by the path either gives it, read in one order whichever unit the reader stands in: the facade's own module reaches it by its label, a unit after both by the facade's path, the shorter, and a unit that may not name the facade by the declaring unit's alone.
#[test]
fn a_name_a_later_unit_exports_is_spelled_by_either_units_path() {
    let lib = mounted("lib", "pub mod deep {\n    pub def x: /std/Nat = 1;\n}");
    let facade = mounted("facade", "pub use /lib/deep/{x}");
    let reader = mounted("reader", "pub def read: /std/Nat = /facade/x;");
    let units = compile_in_order(&[&lib, &facade, &reader]);
    let x = Global::Authored(Authored::from(["lib", "deep", "x"]));

    with_prelude(|prelude| {
        let inside = units[1]
            .text()
            .expect("a program's unit holds its lowering")
            .spellings(&scope_of(prelude, &units[..1]));
        assert_eq!(
            spell(&inside, &Qualifier::from(["facade"]), None, &x).as_deref(),
            Some("x")
        );

        let after = units[2]
            .text()
            .expect("a program's unit holds its lowering")
            .spellings(&scope_of(prelude, &units[..2]));
        assert_eq!(
            spell(&after, &Qualifier::from(["reader"]), None, &x).as_deref(),
            Some("/facade/x")
        );

        let mut closed = after.clone();
        closed.closed.push(Qualifier::from(["facade"]));
        assert_eq!(
            spell(&closed, &Qualifier::from(["reader"]), None, &x).as_deref(),
            Some("/lib/deep/x")
        );
    });
}

/// A name exported along several paths is listed the same by every compilation.
///
/// `/lib/a/x` is written four ways, its own path and three re-exports, and the lowering reaches the modules exporting it through tables it walks in a hash's order. The paths a report is handed for a name are listed its own first and then by path, so sixteen compilations hand over one list; in the order they were reached, two would agree one time in six.
#[test]
fn a_name_exported_along_several_paths_is_listed_the_same_every_time() {
    let source = "pub mod a {\n    pub def x: /std/Nat = 1;\n}\npub mod b {\n    pub use /lib/a/{x}\n}\npub mod c {\n    pub use /lib/a/{x}\n}\npub mod d {\n    pub use /lib/a/{x}\n}";

    for _ in 0..16 {
        let unit = unit_of(source);
        let spellings = with_prelude(|prelude| {
            let scope = prelude
                .iter()
                .map(|root| root.text().expect("a program's unit holds its lowering"))
                .collect::<Vec<_>>();
            unit.text()
                .expect("a program's unit holds its lowering")
                .spellings(&scope)
        });
        let own = spellings.units.last().expect("the unit's own paths");
        let written = own
            .paths
            .iter()
            .map(|(_, written)| written)
            .find(|written| written.len() > 1)
            .expect("a name written several ways")
            .iter()
            .map(|written| written.path.join())
            .collect::<Vec<_>>();

        assert_eq!(written, ["/lib/a/x", "/lib/b/x", "/lib/c/x", "/lib/d/x"]);
    }
}

/// A unit compiled after another restores none of the other's records. What its elaboration reads of an earlier unit's is what was concluded of each definition, which the earlier unit stores with what it is for its successors ([`Unit::classifications`]): so one whose every record is unreadable stands before another as one whose records read does, the later unit's definition total because the one it calls is, where a definition nothing is concluded of passes on a partial verdict.
#[test]
fn a_unit_compiled_after_another_restores_none_of_its_records() {
    let earlier = unit_of("pub def twice(n: /std/Nat) -> /std/Nat => /std/Nat/add(n, n);");
    let unreadable = restored_with_unreadable_records(&earlier);
    let totality = |after: &Unit| {
        unit_after("after", "pub def four: /std/Nat = /lib/twice(2);", &[after])
            .classifications()
            .classified(&Global::Authored(Authored::from(["after", "four"])))
            .and_then(|classified| classified.totality)
    };

    assert_eq!(totality(&earlier), Some(Totality::Total));
    assert_eq!(totality(&unreadable), Some(Totality::Total));
    assert!(
        catch_unwind(AssertUnwindSafe(|| {
            unreadable.traces();
        }))
        .is_err(),
        "a record of the unit is read by nothing that asked for one"
    );
}

/// What the record of `/lib/<name>` in `unit` calls the type its second written binder was opened at.
fn opened_at<'u>(unit: &'u Unit, name: &str) -> Option<&'u str> {
    let name = Global::Authored(Authored::from(["lib", name]));
    let held = unit.traces().held(&name).expect("the declaration's record");
    let (_, type_) = &held.concluded().binders[1];
    let Subterm::Var(var) = type_.as_ref() else {
        panic!("the binder is opened at no local: {type_:?}");
    };

    var.as_free().expect("a free local").hint()
}

/// A record restored from a stored unit calls a local what its own declaration's text does. `first` and `second` each bind a type first, one as `A` and one as `B`, and a declaration counts its binders from its own floor, so the two types are one index; a unit stores its declarations' records as one run, consed in one table, and each record comes back holding its own.
#[test]
fn a_restored_record_calls_a_local_what_its_own_declaration_does() {
    let unit = restored(&unit_of(
        "pub def first(@A: Type, a: A) -> A => a;\n\npub def second(@B: Type, b: B) -> B => b;\n",
    ));

    assert_eq!(opened_at(&unit, "first"), Some("A"));
    assert_eq!(opened_at(&unit, "second"), Some("B"));
}

/// A program that checks restores no anchors of the units before it, where their declarations lie in their texts. The anchors are gathered where a report is first placed, and a program that checks and schedules no test places none: so a unit whose stored texts are unreadable stands before one.
#[test]
fn a_program_that_checks_restores_no_anchors_of_the_units_before_it() {
    let earlier = unit_of("pub def two: /std/Nat = 2;");
    let unreadable = restored_with_unreadable_anchors(&earlier);

    assert!(
        checked_after(
            "def _two: /std/Nat = /lib/two;\n\n/std/Io/pure(())",
            &[&unreadable]
        )
        .verdict
        .is_ok()
    );
    assert!(
        catch_unwind(AssertUnwindSafe(|| {
            unreadable.anchors();
        }))
        .is_err(),
        "the unit's anchors are read by nothing that asked for them"
    );
}

/// A unit two modules of which each declare a type, a concept and a function, so that names of one declaration share what it minted.
const TWO_MODULES: &str = "use /std/{Nat}

pub mod shapes {
    use /std/{Nat}

    pub induct Shape: pub Type
    | dot()
    | line(length: Nat)
    end

    pub def long(shape: Shape) -> Nat =>
        match shape
        | dot() => 0
        | line(length) => length
        end;
}

pub concept Sized(A: Type): Type {
    size(a: A) -> Nat,
}

pub def twice(n: Nat) -> Nat => n + n;
";

/// A unit compiled after another restores nothing of what the other's lowering minted, where each binder and each name of its text is written: what it asks of that is the module each declaration is written in, which the unit stores with what it is for its successors ([`PreparedText::islands`]). So a unit whose every mint is unreadable stands before another that names its type, its constructors, its concept's method and its functions.
#[test]
fn a_unit_compiled_after_another_restores_nothing_its_lowering_minted() {
    let unreadable = restored_with_unreadable_mints(&unit_of(TWO_MODULES));

    unit_after(
        "after",
        "use /lib/shapes/{Shape, long}

pub def size(n: /std/Nat) -> /std/Nat => /lib/twice(long(Shape/line(n)));

pub def sized(@A: Type, a: A, use /lib/Sized(A)) -> /std/Nat => /lib/Sized/size(a);
",
        &[&unreadable],
    );
    assert!(
        catch_unwind(AssertUnwindSafe(|| {
            unreadable
                .text()
                .expect("a program's unit holds its lowering")
                .minted();
        }))
        .is_err(),
        "what the unit's lowering minted is read by nothing that asked for it"
    );
}

/// What a lowering minted is restored as it was held, the names of one declaration sharing one entry, and the module each declaration is written in is what the entry says it is.
#[test]
fn what_a_lowering_minted_is_restored_as_it_was_held() {
    let unit = unit_of(TWO_MODULES);
    let back = restored(&unit);
    let held = unit.text().expect("a program's unit holds its lowering");
    let read = back.text().expect("a program's unit holds its lowering");

    assert_eq!(held.minted(), read.minted());
    assert_eq!(held.islands(), read.islands());
    for (name, mints) in read.minted().from.iter() {
        assert_eq!(read.islands().of(name), mints.island, "{name:?}");
    }

    let of = |constructor: &str| {
        let name = Global::Authored(Authored::from(["lib", "shapes", "Shape", constructor]));
        Rc::clone(
            read.minted()
                .from
                .get(&name)
                .expect("a declaration's mints"),
        )
    };
    assert!(Rc::ptr_eq(&of("dot"), &of("line")));
}

/// Each lowered item a unit keeps as it was stored, restored or kept from its baseline over an edit, archives again to the bytes it was stored as, which a filing hands on as they are ([`PreparedText::items_blobs`]).
#[test]
fn an_item_kept_as_it_was_stored_archives_again_to_its_stored_bytes() {
    let baseline = restored(&unit_of(LABELLED));
    let edited = recompile_over(
        &fill!("${LABELLED}\npub def more: Nat = 0;\n", LABELLED),
        &baseline,
    )
    .unwrap();

    for unit in [&baseline, &edited] {
        let items = &unit
            .text()
            .expect("a program's unit holds its lowering")
            .core()
            .items;
        let mut kept = 0;
        for place in items.places() {
            let Some(stored) = items.part(place) else {
                continue;
            };
            assert!(
                curios_archive::to_bytes(&items[place])
                    .is_ok_and(|made| *made == *stored.bytes.as_slice()),
                "item {place} archives again to the bytes it was stored as"
            );
            kept += 1;
        }
        assert!(kept > 0, "the unit keeps items as they were stored");
    }
}

/// A unit in scope declaring `double` and `label`, whose text writes a `Str`.
const LABELLED: &str = "use /std/{Nat, Str}

pub def double(n: Nat) -> Nat => n + n;

pub def label(s: Nat) -> Str => \"x\";
";

/// `has` unfolds `double` and hands `label` to `List/map`, whose element type is solved to the `Str` that `label`'s text writes.
const READS_A_TERM: &str = "use /std/{Eq, List, Str}
use /dep/{double, label}

pub def has: {Eq()(double(1), 2), List(Str)} = (Eq/refl(), List/map([1], label));
";

/// A declaration files the places of its own text alone, so a unit is stored alike compiled after a unit in scope held as that unit was compiled and after the same unit restored: the `Str` `has` settles `List/map`'s element type at is `label`'s, a term that carries its position in the `/dep` compiled in the same process and none in the one restored, and is read under none of either, so no place is filed for it.
#[test]
fn a_declaration_files_the_places_of_its_own_text_alone() {
    let dependency = unit_after("dep", LABELLED, &[]);

    let in_hand = unit_after("lib", READS_A_TERM, &[&dependency]);
    let over_restored = unit_after("lib", READS_A_TERM, &[&restored(&dependency)]);

    assert_stored_alike(&in_hand, &over_restored);
}

/// A unit is stored alike however a unit in its scope was come by: `/dep` in hand, restored from the one run a filing writes, and restored from a run for each item, as a filing an item leaves it. `/dep` is all that `stuck` reads in [`A_BAD_SCAN`], and `/app` is `stuck`, which compares the `Scan/bad()` that `interrupted`'s signature names with the one `from_bad`'s does. The two are one node where `/dep` is read from one run and two where it is in hand or lies in a run an item, and the walk that pairs two terms' levels passes over one node and asks what `bad` declares of two.
#[test]
fn a_unit_is_stored_alike_however_one_in_its_scope_was_come_by() {
    let (read, stuck) = A_BAD_SCAN
        .split_once("pub def stuck")
        .expect("the scan declares `stuck`");
    let app = [
        "use /std/{Nat, Eq}\nuse /std/Bool/{False}\nuse /dep/{Scan, step, from, from_bad, interrupted}\n\npub def stuck",
        stuck,
    ]
    .concat();
    let dependency = unit_after("dep", read, &[]);
    let stored = dependency.stored().expect("a unit serializes");
    let one_run = restored_as_filed(&stored, |_| ());
    let a_run_an_item = restored_as_filed(&stored, |digest| *digest);

    let in_hand = unit_after("app", &app, &[&dependency]);

    assert_stored_alike(&in_hand, &unit_after("app", &app, &[&one_run]));
    assert_stored_alike(&in_hand, &unit_after("app", &app, &[&a_run_an_item]));
}

/// A unit is stored alike over a library however many runs the library was restored from: the declarations of a program that decodes a document, after `/std` as an ordinary unit, whose reads are recorded, restored from the one run it is imaged in and from seven.
#[test]
fn a_unit_is_stored_alike_over_a_library_restored_from_one_run_and_from_several() {
    let declarations = include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../programs/toml_round_trip.crs"
    ))
    .trim_end()
    .strip_suffix("execute()")
    .expect("the program closes by performing `execute`");

    with_prelude(|prelude| {
        let [system, library] = prelude else {
            panic!("the prelude is two roots");
        };
        let stored = library.imaged().expect("a unit serializes");
        let over = |library: &Unit| unit_over("app", declarations, &[*system, library]);

        assert_stored_alike(
            &over(&restored_as_filed(&stored, |_| ())),
            &over(&restored_as_filed(&stored, |digest| {
                digest.as_bytes()[0] % 7
            })),
        );
    });
}
