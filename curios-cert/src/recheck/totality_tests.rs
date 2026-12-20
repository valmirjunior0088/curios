//! Totality verdicts across walks: the certifier's record read where a unit is carried, and a unit with none classified by the walk that reads it.

use {
    super::test_support::*,
    crate::*,
    curios_analysis::Erased,
    curios_common::{Qualifier, fill, test_support::*},
    curios_core::{Abroad, Certification, Certified, Definitions, Global, Totality},
};

/// `Vouched`, a proposition of one case holding a unit, which is not defined.
const VOUCHED: &str = r#"
induct /Vouched: pub Prop
| qed(u: {})
end
"#;

/// `sink`, which does not terminate, and `reaches : (Nat) -> Nat`, which calls it: a library one of whose definitions reaches a partial one.
const LIBRARY: &str = r#"
let /sink: (n: #NatType) -> #NatType =
    #{node = Rec}
    (let x: (n: #NatType) -> #NatType = (n2: #NatType) => x(n2);
    x);

let /reaches: (m: #NatType) -> #NatType =
    (m: #NatType) => /sink(m);
"#;

/// `keep`, a proof of `Vouched` from a function, which no checker unfolds, so a function handed it stays.
const KEEP: &str = r#"
let /keep: (g: (n: #NatType) -> #NatType) -> #{node = InductType} /Vouched() =
    (g: (n: #NatType) -> #NatType) => #{node = Variant} /Vouched/qed(());
"#;

/// `held : Vouched`, a proof handing `reaches` to [`KEEP`]'s `keep`.
const HELD: &str = r#"
let /held: #{node = InductType} /Vouched() = /keep(/reaches);
"#;

/// [`LIBRARY`], with [`VOUCHED`] and the proof [`HELD`] beside it where `held` is.
fn reaching_library(held: bool) -> Definitions {
    match held {
        true => core_text_module(&fill!(
            "${VOUCHED}${LIBRARY}${KEEP}${HELD}",
            VOUCHED,
            LIBRARY,
            KEEP,
            HELD
        )),
        false => core_text_module(LIBRARY),
    }
}

/// The proof [`HELD`], carried over a library it reads `reaches` of.
fn carried_proof_definitions() -> Definitions {
    core_text_module(&fill!("${VOUCHED}${KEEP}${HELD}", VOUCHED, KEEP, HELD))
}

/// Partiality is a classification: a definition reaching a partial one is accepted, and a rule refusing every mention of a partial definition would break the language.
#[test]
fn a_definition_reaching_a_partial_one_is_accepted() {
    assert_eq!(
        text_refusals(LIBRARY),
        Vec::new(),
        "a definition reaching a partial one was refused",
    );
}

/// The definition a proof reaches partiality through.
fn reaches() -> Global {
    Global::Authored(Qualifier::from(["reaches"]))
}

/// The definition `reaches` calls, which does not terminate.
fn sink() -> Global {
    Global::Authored(Qualifier::from(["sink"]))
}

/// Whether `verdicts` refuse `held : Vouched` for reaching `sink` — the refusal a walk owes the proof whenever it knows `reaches` is partial: the proof names `reaches`, and reduced, its value calls `sink`, which it keeps.
fn refuses_the_proof_reaching_partiality(verdicts: &[Refusal]) -> bool {
    verdicts.iter().any(|verdict| {
        verdict.name.as_ref() == Some(&Global::Authored(Qualifier::from(["held"])))
            && matches!(
                &verdict.error,
                Error::NotTotal {
                    erased: Erased::Proof,
                    reached: Some(name),
                } if *name == sink()
            )
    })
}

/// The walk over `judged`, the library mounted beneath it as the compile path mounts a unit — with `certification` as the record filed beside it.
fn carried_beneath(judged: &Definitions, certification: &Certification) -> Vec<Refusal> {
    fixture_refusals(
        judged,
        1_000_000,
        &AlreadyJudged::with(&reaching_library(false), certification).globals(),
        SYNTAX,
    )
}

/// A later walk reads a carried unit's totality from the certifier's record: the library certified alone leaves `reaches` partial in its record, and the proof reaching it, judged beneath that record, is refused exactly as it is judged fresh in one module with the library.
#[test]
fn a_carried_units_totality_is_read_from_the_certifiers_record() {
    let library = text_certified(LIBRARY);
    assert_eq!(library.refusals(), Vec::new(), "the library is certified");
    assert_eq!(
        library.certification().totality(&reaches()),
        Some(Totality::Partial)
    );

    let carried = carried_beneath(&carried_proof_definitions(), library.certification());
    assert!(
        refuses_the_proof_reaching_partiality(&carried),
        "carried beneath its record, the proof reaching a partial definition must be refused: {carried:?}",
    );

    let judged = fixture_refusals(&reaching_library(true), BUDGET, &Globals::default(), SYNTAX);
    assert!(
        refuses_the_proof_reaching_partiality(&judged),
        "judged fresh, the same proof must be refused for reaching a partial definition: {judged:?}",
    );
}

/// Proof totality fires at an argument position, where the corpus never reaches it.
///
/// [The soundness board](../../../documentation/design/soundness/the-soundness-board.md)'s *Rejected* paragraph says the corpus "passes proof totality inert at argument positions", so a fixture reaching it has to be constructed. This is one: `held : Nat = ((p : Vouched) => 0)(keep(reaches))`, whose only recorded position naming `reaches` is the argument — `held`'s type and body sit at `Nat`, which the classification records nothing for. The control is the same term with `Vouched/qed(())` in the argument's place, which names nothing partial and must stay accepted.
#[test]
fn a_proof_at_an_argument_position_reaching_a_partial_definition_is_refused() {
    let at_an_argument = |proof: &str| {
        text_refusals(&fill!(
            "${VOUCHED}${LIBRARY}${KEEP}\nlet /held: #NatType =\n    ((p: #{node = InductType} /Vouched()) => 0)(${proof});",
            VOUCHED,
            LIBRARY,
            KEEP,
            proof
        ))
    };

    let verdicts = at_an_argument("/keep(/reaches)");
    assert!(
        refuses_the_proof_reaching_partiality(&verdicts),
        "a proof at an argument position reaching a partial definition was not refused: {verdicts:?}",
    );
    assert_eq!(
        at_an_argument("#{node = Variant} /Vouched/qed(())"),
        Vec::new(),
        "the same argument position holding a total proof was refused",
    );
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
    let mut entries = vec![
        believed(Global::Authored(Qualifier::from(["sink"]))),
        believed(reaches()),
    ];
    if extra {
        entries.push((
            Global::Authored(Qualifier::from(["held"])),
            Certified {
                totality: Totality::Partial,
                ..Certified::default()
            },
        ));
    }

    Certification::of(entries, [], [], Abroad::default())
}

/// [`carried_proof_definitions`] with `again : Vouched = held` beside the proof: a reader of `held` at a proof position, which a walk taking `held` for partial refuses.
fn carried_proof_and_its_reader() -> Definitions {
    core_text_module(&fill!(
        "${VOUCHED}${KEEP}${HELD}\nlet /again: #{node = InductType} /Vouched() = /held;",
        VOUCHED,
        KEEP,
        HELD
    ))
}

/// A record answers for the unit it was filed with and for no name beside it: an entry under a name the unit does not declare classifies nothing.
///
/// `Globals::partial` asks the record of the unit in scope that holds the name, and no other, so a record may carry an entry its unit answers for nowhere and classify nothing by it. The record here answers for the library and calls both its definitions total, so the proof beneath it and `again`, which reads the proof, are certified; the same record with `held` added as `Partial` — the judged module's own name, which the library does not declare — must certify them still. Read off any record holding the name, the entry would classify the judged module's `held` partial and refuse `again` for reaching it, a verdict nothing in scope has any standing to raise.
#[test]
fn a_record_answers_for_no_name_its_unit_does_not_declare() {
    assert_eq!(
        carried_beneath(
            &carried_proof_and_its_reader(),
            &covering_the_library(false)
        ),
        Vec::new(),
        "a record covering its unit and calling it total is believed",
    );
    assert_eq!(
        carried_beneath(&carried_proof_and_its_reader(), &covering_the_library(true)),
        Vec::new(),
        "an entry under a name the unit does not declare classified the judged module's own",
    );
}

/// A proof reaching two partial definitions is refused by the one written first, whichever spells first, as the elaborator refuses one. Each is handed to `/keep`, a proof, which no checker unfolds, so reduction keeps both.
#[test]
fn a_proof_reaching_two_partial_definitions_names_the_first_written() {
    for (first, second) in [("zeta", "alpha"), ("alpha", "zeta")] {
        let verdicts = text_refusals(&fill!(
            r#"${VOUCHED}
let /${first}: (n: #NatType) -> #NatType =
    #{node = Rec}
    (let x: (n: #NatType) -> #NatType = (n2: #NatType) => x(n2);
    x);

let /${second}: (n: #NatType) -> #NatType =
    #{node = Rec}
    (let x: (n: #NatType) -> #NatType = (n2: #NatType) => x(n2);
    x);

let /keep: (g: (n: #NatType) -> #NatType, h: (n: #NatType) -> #NatType) ->
    #{node = InductType}
    /Vouched() =
    (g: (n: #NatType) -> #NatType, h: (n: #NatType) -> #NatType) =>
        #{node = Variant} /Vouched/qed(());

let /held: #{node = InductType} /Vouched() = /keep(/${first}, /${second});
"#,
            VOUCHED,
            first,
            second
        ));

        assert!(
            refuses(&verdicts, Some("held"), |error| matches!(
                error,
                Error::NotTotal {
                    erased: Erased::Proof,
                    reached: Some(name),
                } if *name == global(first)
            )),
            "a proof reaching `{first}` and then `{second}` was not refused by `{first}`: {verdicts:?}",
        );
    }
}

/// A carried unit's definition its record calls `Unfounded` is held beneath that record with nothing to unfold to, and one it calls `Partial` with its body: what keeps a library's loop folded in every unit that reads it. `sink` encloses a group that does not descend, and `reaches` calls it.
#[test]
fn a_carried_units_unfounded_definition_unfolds_to_nothing() {
    let library = text_certified(LIBRARY);
    let sink = Global::Authored(Qualifier::from(["sink"]));
    assert_eq!(
        library.certification().totality(&sink),
        Some(Totality::Unfounded)
    );

    let carried = AlreadyJudged::with(&reaching_library(false), library.certification());
    let globals = carried.globals();
    assert!(globals.held(&sink).expect("in scope").value.is_none());
    assert!(globals.held(&reaches()).expect("in scope").value.is_some());
}

/// `Pick`, a family whose cases a value tells apart, and `early : Nat`, a match on `Pick/l()` whose `r` arm, which no reduction takes and no rule types, holds `${arm}`.
const AN_ARM_NO_REDUCTION_TAKES: &str = r#"
induct /Pick: pub Type
| l()
| r()
end

let /early: #NatType =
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
let /late: #NatType =
    #{node = Rec, descends = true}
    (let x: #NatType = x;
    x);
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
let /other: (n: #NatType) -> #NatType =
    ${other};

let /either: (b: #BoolType) -> (n: #NatType) -> #NatType =
    (b: #BoolType) =>
        #{goal = (n: #NatType) -> #NatType}
        match b
        | false => /sink
        | true => (n: #NatType) => /other(/other(n))
        end;
"#;

/// A proof whose reduction leaves a name under a binder is asked that name's verdict and has read it: where the name stops being known to terminate and nothing else the proof read moves, a walk over the baseline refuses the proof as a whole walk does.
#[test]
fn a_proof_is_judged_again_where_a_name_its_reduction_leaves_unread_loses_its_verdict() {
    let module = |other: &str| {
        core_text_module(&fill!(
            "${VOUCHED}${LIBRARY}${chosen}${KEEP}${held}",
            VOUCHED,
            LIBRARY,
            chosen = fill!(A_NAME_LEFT_UNDER_A_BINDER, other),
            KEEP,
            held = "\nlet /held: #{node = InductType} /Vouched() = /keep(/either(true));\n"
        ))
    };
    let baseline = walked(&module("(n: #NatType) => n"));
    let edited = module(
        "#{node = Rec}\n    (let x: (n: #NatType) -> #NatType = (n2: #NatType) => x(n2);\n    x)",
    );
    let reaches_other = |verdicts: &[Refusal]| {
        verdicts.len() == 1
            && refuses(verdicts, Some("held"), |error| {
                matches!(
                    error,
                    Error::NotTotal {
                        erased: Erased::Proof,
                        reached: Some(reached),
                    } if *reached == global("other")
                )
            })
    };

    assert!(reaches_other(put().module(&edited, None).refusals()));
    assert!(reaches_other(
        walked_over(&edited, baseline.definitions(), baseline.certification()).refusals()
    ));
}
