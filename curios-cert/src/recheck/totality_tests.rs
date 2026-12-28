//! Totality verdicts across walks: the certifier's record read where a unit is carried, and a unit with none classified by the walk that reads it.

use {
    super::test_support::*,
    crate::*,
    curios_common::{Qualifier, fill},
    curios_core::{Abroad, Certification, Certified, Declarations, Global, Totality},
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

/// Partiality is a classification: a definition reaching a partial one is accepted, and a rule refusing every mention of a partial definition would break the language.
#[test]
fn a_definition_reaching_a_partial_one_is_accepted() {
    assert_eq!(
        text_refusals(LIBRARY),
        Vec::new(),
        "a definition reaching a partial one was refused",
    );
}

/// The walk over the module `text` writes, [`LIBRARY`] mounted beneath it as the compile path mounts a unit, with `certification` as the record filed beside it.
fn carried_beneath(text: &str, certification: &Certification) -> Rechecked<Declarations> {
    fixture_certified(
        &core_text_module(text),
        BUDGET,
        &AlreadyJudged::with(&core_text_module(LIBRARY), certification).globals(),
    )
}

/// A later walk reads a carried unit's totality from the certifier's record: the library certified alone leaves `reaches` partial in its record, and what computes by it, judged beneath that record, is filed exactly as it is judged fresh in one module with the library.
#[test]
fn a_carried_units_totality_is_read_from_the_certifiers_record() {
    let library = text_certified(LIBRARY);
    assert_eq!(
        library.certification().totality(&global("reaches")),
        Some(Totality::Partial)
    );

    for walked in [
        carried_beneath(HELD, library.certification()),
        text_certified(&fill!("${LIBRARY}${HELD}", LIBRARY, HELD)),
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
    let library = text_certified(LIBRARY);
    let sink = global("sink");
    assert_eq!(
        library.certification().totality(&sink),
        Some(Totality::Unfounded)
    );

    let module = core_text_module(LIBRARY);
    let carried = AlreadyJudged::with(&module, library.certification());
    let globals = carried.globals();
    assert!(globals.held(&sink).expect("in scope").value.is_none());
    assert!(
        globals
            .held(&global("reaches"))
            .expect("in scope")
            .value
            .is_some()
    );
}

/// `Pick`, a family whose cases a value tells apart, and `early : Nat`, a match on `Pick/l()` whose `r` arm, which no reduction takes and no rule types, holds `${arm}`.
const AN_ARM_NO_REDUCTION_TAKES: &str = r#"
induct /Pick: pub Type
| l()
| r()
end

def /early: #NatType =
    #{goal = #NatType, cases = {family = /Pick}}
    match
        #{node = Variant}
        /Pick/l()
    | l() =>
        0
    | r() =>
        ${arm}
    end;
"#;

/// `late`, a definition whose recursion does not descend.
const LATE: &str = r#"
#{rec = /late}
def /late: #NatType = /late;
"#;

/// Whether `verdicts` refuse the declaration `name` at the root, or the closing term where it is `None`, as one naming `missing`, for which no declaration is registered.
fn refuses_as_undeclared(verdicts: &[Refusal], name: Option<&str>, missing: &str) -> bool {
    refuses(
        verdicts,
        name,
        |error| matches!(error, Error::Undeclared(undeclared) if *undeclared == global(missing)),
    )
}

/// A name in an arm no reduction takes is typed by no rule, and is read for its verdict alone, so where nothing declares it nothing answers for it, and the definition holding it is refused as naming no declaration, as a rule typing the name would refuse it.
#[test]
fn a_name_nothing_declares_in_an_arm_no_reduction_takes_is_refused() {
    let arm = "/nowhere";
    let verdicts = text_refusals(&fill!(AN_ARM_NO_REDUCTION_TAKES, arm));

    assert!(
        refuses_as_undeclared(&verdicts, Some("early"), "nowhere"),
        "a name nothing declares was taken in an arm no reduction takes: {verdicts:?}",
    );
}

/// A family or a record named in an arm no reduction takes is typed by no rule and asked no verdict, so it is held to an entry once the definition is judged: a former, a match's family and a projection's structure nothing declares each refuse it, and one the module declares does not.
#[test]
fn an_entry_nothing_declares_in_an_arm_no_reduction_takes_is_refused() {
    for arm in [
        "#{node = StructType} /nowhere()",
        "#{goal = #NatType, cases = {family = /nowhere}} match 0 end",
        "#{field = Struct(/nowhere, 0)} (0).0",
    ] {
        let verdicts = text_refusals(&fill!(AN_ARM_NO_REDUCTION_TAKES, arm));

        assert!(
            refuses_as_undeclared(&verdicts, Some("early"), "nowhere"),
            "{arm}: {verdicts:?}",
        );
    }

    let arm = "#{goal = #NatType, cases = {family = /Pick}} match #{node = Variant} /Pick/l() | l() => 0 | r() => 0 end";
    assert_eq!(
        text_refusals(&fill!(AN_ARM_NO_REDUCTION_TAKES, arm)),
        Vec::new()
    );
}

/// The entry is held to the entries it names as an item is. Its arm that no reduction takes names the former of `nowhere`, which nothing declares.
#[test]
fn an_entry_nothing_declares_in_an_arm_of_the_closing_term_is_refused() {
    let verdicts = text_refusals(
        r#"
induct /Pick: pub Type
| l()
| r()
end

#{goal = #NatType, cases = {family = /Pick}}
match
    #{node = Variant}
    /Pick/l()
| l() =>
    0
| r() =>
    #{node = StructType}
    /nowhere()
end
: #NatType
"#,
    );

    assert!(
        refuses_as_undeclared(&verdicts, None, "nowhere"),
        "{verdicts:?}"
    );
}

/// A definition the module declares after the one whose untyped arm names it has no verdict there either: `late` does not descend, and read as total it would leave `early` recorded `Total` while it names a definition that does not end.
#[test]
fn a_later_definition_in_an_arm_no_reduction_takes_is_refused() {
    let arm = "/late";
    let early = fill!(AN_ARM_NO_REDUCTION_TAKES, arm);
    let verdicts = text_refusals(&fill!("${early}${LATE}", early, LATE));

    assert!(
        refuses_as_undeclared(&verdicts, Some("early"), "late"),
        "a later definition was read in an arm no reduction takes before it was classified: {verdicts:?}",
    );
}

/// The entry reads what it reaches as an item does, before it is judged. Its arm that no reduction takes names `nowhere`, which nothing declares.
#[test]
fn a_name_nothing_declares_in_an_arm_of_the_entry_is_refused() {
    let verdicts = text_refusals(
        r#"
induct /Pick: pub Type
| l()
| r()
end

#{goal = #NatType, cases = {family = /Pick}}
match
    #{node = Variant}
    /Pick/l()
| l() =>
    0
| r() =>
    /nowhere
end
: #NatType
"#,
    );

    assert!(
        refuses_as_undeclared(&verdicts, None, "nowhere"),
        "the entry took a name nothing declares in an arm no reduction takes: {verdicts:?}",
    );
}

/// `Vouched`, a proposition of one case holding a unit, which is not defined.
const VOUCHED: &str = r#"
induct /Vouched: pub Prop
| qed(u: {})
end
"#;

/// A family's former and its constructors are settled by the walk that accepts its entry, and recorded `Total`, being made of that entry, by the walk's own verdict and never by a lookup's answer for a name it holds none for.
#[test]
fn a_familys_former_and_constructors_are_recorded_total() {
    let walked = text_certified(VOUCHED);
    assert_eq!(walked.refusals(), Vec::new(), "the family is accepted");

    for qualifier in [
        Qualifier::from(["Vouched"]),
        Qualifier::from(["Vouched", "qed"]),
    ] {
        let name = Global::Authored(qualifier);
        assert_eq!(
            walked.certification().totality(&name),
            Some(Totality::Total),
            "{name:?}",
        );
    }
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
        core_text_module(&fill!(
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
        put().module(&edited, None),
        walked_over(&edited, baseline.declarations(), baseline.certification()),
    ] {
        assert_eq!(
            walked.certification().totality(&global("held")),
            Some(Totality::Partial)
        );
    }
}
