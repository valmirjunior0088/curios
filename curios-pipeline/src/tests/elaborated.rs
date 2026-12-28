//! What a compile tells a reader of its subject's declarations as elaboration established them: the unit's module with the certifier's record where the unit was made, and where it was refused, the declarations that elaborated.

use {
    super::test_support::*,
    crate::*,
    curios_core::{Certification, Declarations},
    curios_elab::{Concluded, Traces},
    curios_lower::{PreparedText, UnitSource},
    curios_prelude::with_prelude,
    curios_surface::{RootSource, SYNTAX},
    curios_unit::{Predecessors, Unit},
    std::{cell::RefCell, collections::BTreeSet, io},
};

const PROGRAM: &str = "use /std/{Nat}\ndef seven: Nat = 7;\ndef eight: Nat = 8;\ndef double(n: Nat) -> Nat => n + n;\ndef quad(n: Nat) -> Nat => double(double(n));\n/std/print(\"\")\n";

/// What compiling `source` through `cache` tells of its declarations as elaboration established them: the path of each name they declare, whether the certifier's record came with them, and whether a place of the closing term settled at a type. None where it told nothing.
fn told(source: &str, cache: Option<&dyn Cache>) -> Option<(BTreeSet<String>, bool, bool)> {
    let entrypoint = entrypoint_of(source);
    let told = RefCell::new(None);
    let elaborated = |_: &[&Unit],
                      _: &PreparedText,
                      declarations: &Declarations,
                      _: &Traces,
                      closing: &Concluded,
                      certification: Option<&Certification>| {
        let names = declarations
            .items
            .iter()
            .flat_map(|item| item.declared_names())
            .map(|name| name.path())
            .collect();
        *told.borrow_mut() = Some((names, certification.is_some(), !closing.settled.is_empty()));
    };

    // The compile's own verdict is beside the point: what it told is.
    let _ = with_prelude(|prelude| {
        compile_entrypoint(
            &Judging::default(),
            Predecessors::over(prelude),
            &SYNTAX,
            &UnitSource::entry(&entrypoint, &RootSource::none()),
            cache,
            EntryTail::Program,
            Told {
                observe: &mut |_: Stage<'_>| {},
                read: None,
                elaborated: Some(&elaborated),
                progress: &mut |_| {},
            },
        )
    });

    told.take()
}

/// The paths `paths` name.
fn paths(paths: &[&str]) -> BTreeSet<String> {
    paths.iter().map(|path| path.to_string()).collect()
}

/// A program its checks accept tells its declarations' module, with the record the certifier filed of it.
#[test]
fn an_accepted_program_tells_its_module_with_the_certifiers_record() {
    assert_eq!(
        told(PROGRAM, None),
        Some((paths(&["/seven", "/eight", "/double", "/quad"]), true, true))
    );
}

/// A cache that hands back the unit it kept, as a cabinet does, and offers no baseline.
#[derive(Default)]
struct Restoring(Keeping);

impl Cache for Restoring {
    fn get(&self, _: &UnitSource<'_>) -> Option<Unit> {
        self.0.kept.borrow().clone()
    }

    fn baseline(&self, _: &UnitSource<'_>, _: Option<&Unit>) -> Option<Earlier> {
        None
    }

    fn put(&self, source: &UnitSource<'_>, unit: &Unit) -> io::Result<Took> {
        self.0.put(source, unit)
    }
}

/// Over declarations a cache hands back, the closing term is elaborated alone, and what was concluded of it is told as it is where the walk elaborated it: nothing where it is refused, the declarations standing with their record.
#[test]
fn a_restored_program_tells_what_its_closing_term_concluded() {
    let cache = Restoring::default();
    let every = || paths(&["/seven", "/eight", "/double", "/quad"]);
    told(PROGRAM, Some(&cache));
    assert!(
        cache.0.kept.borrow().is_some(),
        "the accepted unit was kept"
    );

    assert_eq!(told(PROGRAM, Some(&cache)), Some((every(), true, true)));
    assert_eq!(
        told(&PROGRAM.replace("print(\"\")", "print(7)"), Some(&cache)),
        Some((every(), true, false))
    );
}

/// A written goal hands back no module, and what elaborated is told as beside a refusal: the declarations that finished, the one holding the goal left out, and what the closing term concluded, its own goal or none.
#[test]
fn a_program_holding_a_goal_tells_what_elaborated() {
    let held = PROGRAM.replace("Nat = 8;", "Nat = ?;");
    let closing = PROGRAM.replace("/std/print(\"\")", "let nine = quad(9);\n?");

    assert_eq!(
        told(&held, None),
        Some((paths(&["/seven", "/double", "/quad"]), false, true))
    );
    assert_eq!(
        told(&closing, None),
        Some((
            paths(&["/seven", "/eight", "/double", "/quad"]),
            false,
            true
        ))
    );
}

/// Over the unit its accepted text left, a declaration whose new text holds a goal is told by neither: `eight`, a `Nat` there and a `Str` to come here, is left out.
#[test]
fn a_goal_over_a_kept_unit_leaves_its_declaration_out() {
    let cache = Keeping::default();
    told(PROGRAM, Some(&cache));
    assert!(cache.kept.borrow().is_some(), "the accepted unit was kept");
    let held = PROGRAM.replace("eight: Nat = 8", "eight: /std/Str = ?");

    assert_eq!(
        told(&held, Some(&cache)),
        Some((paths(&["/seven", "/double", "/quad"]), false, true))
    );
}

/// A closing term refused in the walk concludes nothing, and every declaration is told.
#[test]
fn a_refused_closing_term_tells_the_declarations_alone() {
    assert_eq!(
        told(&PROGRAM.replace("print(\"\")", "print(7)"), None),
        Some((
            paths(&["/seven", "/eight", "/double", "/quad"]),
            false,
            false
        ))
    );
}

/// A program elaboration refuses tells the declarations that elaborated, with no record: the refused one stays out, and so does the one reaching it.
#[test]
fn a_refused_program_tells_the_declarations_that_elaborated() {
    let refused = PROGRAM.replace("n + n", "true");

    assert_eq!(
        told(&refused, None),
        Some((paths(&["/seven", "/eight"]), false, true))
    );
}

/// Over the unit a cache kept, a refused edit tells what its walk made and what it kept: `eight` is elaborated again, `seven` is kept, and neither the refused `double` nor `quad`, which reaches it, is told, though the baseline holds both.
#[test]
fn a_refused_recompile_tells_what_its_walk_made_and_kept() {
    let cache = Keeping::default();
    told(PROGRAM, Some(&cache));
    assert!(cache.kept.borrow().is_some(), "the accepted unit was kept");
    let refused = PROGRAM.replace("n + n", "true").replace("= 8;", "= 9;");

    assert_eq!(
        told(&refused, Some(&cache)),
        Some((paths(&["/seven", "/eight"]), false, true))
    );
}
