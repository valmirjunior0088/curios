//! Totality verdicts across walks: the certifier's record read where a unit is carried, and a definition filed again where what it reaches moved.

use {
    super::test_support::*,
    crate::*,
    curios_cert::test_support::*,
    curios_common::fill,
    curios_core::{Abroad, Declarations, Global, Totality},
};

/// `sink`, which does not terminate, and `reaches : (Nat) -> Nat`, which calls it: a library one of whose definitions reaches a partial one.
const LIBRARY: &str = r#"
#{rec = /sink, inhabitant = () => (n: #NatType) => 0}
def /sink: (n: #NatType) -> #NatType = (n2: #NatType) => /sink(n2);

def /reaches: (m: #NatType) -> #NatType =
    (m: #NatType) => /sink(m);
"#;

/// `held`, a number `reaches` answers.
const HELD: &str = "\ndef /held: #NatType = /reaches(0);\n";

/// The walk over the module `text` writes, [`LIBRARY`] mounted beneath it as the compile path mounts a unit, with `certification` as the record filed beside it.
fn carried_beneath(text: &str, certification: &Certification) -> Rechecked<Declarations> {
    certified(
        &read_module(text),
        &AlreadyJudged::with(&read_module(LIBRARY), certification).globals(),
    )
}

/// A later walk reads a carried unit's totality from the certifier's record: the library certified alone leaves `reaches` partial in its record, and what computes by it, judged beneath that record, is filed exactly as it is judged fresh in one module with the library.
#[test]
fn a_carried_units_totality_is_read_from_the_certifiers_record() {
    let library = walked(&read_module(LIBRARY));
    assert_eq!(
        library.certification().totality(&global("reaches")),
        Some(Totality::Partial)
    );

    for walked in [
        carried_beneath(HELD, library.certification()),
        walked(&read_module(&fill!("${LIBRARY}${HELD}", LIBRARY, HELD))),
    ] {
        assert_eq!(
            walked.certification().totality(&global("held")),
            Some(Totality::Partial)
        );
    }
}

/// A record answering for every name the library holds, each classified `Total` though `sink` loops, and `extra` beside them: `held`, which the unit does not declare and the judged module does. Bytes no walk wrote, which a test mounts and nothing else does.
fn covering_the_library(extra: bool) -> Certification {
    let believed = |name: Global| {
        (
            name,
            Certified {
                totality: Totality::Total,
                ..Certified::default()
            },
        )
    };
    let mut entries = vec![believed(global("sink")), believed(global("reaches"))];
    if extra {
        entries.push((
            global("held"),
            Certified {
                totality: Totality::Partial,
                ..Certified::default()
            },
        ));
    }

    Certification::of(entries, [], [], Abroad::default())
}

/// A record answers for the unit it was filed with and for no name beside it: an entry under a name the unit does not declare classifies nothing.
///
/// A verdict is asked of the record of the unit in scope that holds the name, and of no other, so a record may carry an entry its unit answers for nowhere and classify nothing by it. The record here answers for the library and calls both its definitions total, so `held` beneath it and `again`, which reads `held`, are filed total; the same record with `held` added as `Partial`, the judged module's own name, which the library does not declare, must file them so still. Read off any record holding the name, the entry would classify the judged module's `held`, a verdict nothing in scope has any standing to give.
#[test]
fn a_record_answers_for_no_name_its_unit_does_not_declare() {
    let module = fill!("${HELD}def /again: #NatType = /held;\n", HELD);
    for extra in [false, true] {
        let walked = carried_beneath(&module, &covering_the_library(extra));
        for name in ["held", "again"] {
            assert_eq!(
                walked.certification().totality(&global(name)),
                Some(Totality::Total),
                "`{name}`, with an entry for a name the unit does not declare: {extra}",
            );
        }
    }
}

/// A carried unit's definition its record calls `Unfounded` is held beneath that record with nothing to unfold to, and one it calls `Partial` with its body: what keeps a library's loop folded in every unit that reads it. `sink` is a recursion that does not descend, and `reaches` calls it.
#[test]
fn a_carried_units_unfounded_definition_unfolds_to_nothing() {
    let library = walked(&read_module(LIBRARY));
    let sink = global("sink");
    assert_eq!(
        library.certification().totality(&sink),
        Some(Totality::Unfounded)
    );

    let module = read_module(LIBRARY);
    let carried = AlreadyJudged::with(&module, library.certification());
    let globals = carried.globals();
    assert!(globals.body(&sink).expect("in scope").value.is_none());
    assert!(
        globals
            .body(&global("reaches"))
            .expect("in scope")
            .value
            .is_some()
    );
}

/// `other`, and `either`, which answers `sink` or a function calling `other` twice over, an arm no reduction contracts to `other` and so none unfolds.
const A_NAME_LEFT_UNDER_A_BINDER: &str = r#"
${other}

def /either: (b: #BoolType) -> (n: #NatType) -> #NatType =
    (b: #BoolType) =>
        #{goal = (n: #NatType) -> #NatType}
        match b
        | false => /sink
        | true => (n: #NatType) => /other(/other(n))
        end;
"#;

/// A definition is filed by what it reaches: where a name stops being shown to end and nothing else the definition read moves, a walk over the baseline files it as a whole walk does. `held` reaches `other` by way of `either`, whose arm no reduction contracts to it.
#[test]
fn a_definition_is_filed_again_where_a_name_it_reaches_loses_its_verdict() {
    let module = |other: &str| {
        read_module(&fill!(
            "${LIBRARY}${chosen}${held}",
            LIBRARY,
            chosen = fill!(A_NAME_LEFT_UNDER_A_BINDER, other),
            held = "\ndef /held: #NatType = /either(true)(0);\n"
        ))
    };
    let baseline = walked(&module(
        "def /other: (n: #NatType) -> #NatType = (n: #NatType) => n;",
    ));
    let edited = module(
        "#{rec = /other, inhabitant = () => (n: #NatType) => 0}\ndef /other: (n: #NatType) -> #NatType = (n: #NatType) => /other(n);",
    );

    for walked in [
        certified(&edited, &Globals::default()),
        walked_over(&edited, baseline.declarations(), baseline.certification()),
    ] {
        assert_eq!(
            walked.certification().totality(&global("held")),
            Some(Totality::Partial)
        );
    }
}
