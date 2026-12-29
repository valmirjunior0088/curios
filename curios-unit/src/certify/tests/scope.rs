//! What a mounted unit answers a walk over it: by its record, by the marks its declarations carry, and once for each name.

use {
    super::test_support::*,
    crate::*,
    curios_cert::{Error, Refusal, test_support::*},
    curios_common::fill,
    curios_core::Places,
};

/// A driver mounts a unit once. Mounting one twice is a construction bug.
#[test]
#[should_panic(expected = "a mounted unit redeclared a name already in scope")]
fn a_unit_mounted_twice_is_a_construction_bug() {
    let unit = read_module("induct /Shadowed: pub Type\n| mk(a: #NatType)\nend\n");
    let judged = already_judged(&unit);
    let walked = walked(&unit);
    let places = Places::of(walked.declarations());
    let mut globals = judged.globals();

    globals.mount(Filed {
        declarations: walked.declarations(),
        places: &places,
        certification: walked.certification(),
    });
}

/// `Wrapper(A) : Type 0 | wrap(held : ${held})`, its entry stamped `Strict` in `A` whatever `held` makes of it: elaboration's vector where `held` holds `A` strictly, and a lie where it does not.
const WRAPPER: &str = r#"
#{polarities = [Strict]}
induct /Wrapper(A: Type): pub Type
| wrap(held: ${held})
end
"#;

/// `Outer : Type 0 | c(held : Wrapper(Outer))`, over a unit declaring `Wrapper`.
const STORED_IN_THE_WRAPPER: &str = r#"
induct /Outer: pub Type
| c(held: #{node = InductType} /Wrapper(#{node = InductType} /Outer()))
end
"#;

/// What the walk says of [`STORED_IN_THE_WRAPPER`] over [`WRAPPER`] at `held`, a unit well formed on its own, mounted as the walk over it filed it.
fn stored_refusals(held: &str) -> Vec<Refusal> {
    let unit = read_module(&fill!(WRAPPER, held));

    text_refusals_over(STORED_IN_THE_WRAPPER, &already_judged(&unit).globals())
}

/// The polarity vector a mounted family answers by is the one its unit's record files, never the one its entry carries.
///
/// `Wrapper(A)` holds a function out of `A`, and its entry is stamped `Strict` in `A`: elaboration's vector, and here a lie. `Outer` stores a `Wrapper(Outer)`, so it reaches itself to the left of an arrow and is refused. The control is the same with `Wrapper` holding an `A`: the stamp is then the truth and `Outer` is accepted.
#[test]
fn a_mounted_family_answers_by_the_polarities_its_record_files() {
    let verdicts = stored_refusals("(taken: A) -> #NatType");
    assert!(
        refuses(&verdicts, Some("Outer"), |error| matches!(
            error,
            Error::NotPositive { .. }
        )),
        "`Outer` was accepted on a `Strict` its entry's stamp claims: {verdicts:?}",
    );

    assert_eq!(stored_refusals("A"), Vec::new());
}

/// `E`, which has no value, and `R(X)`, of the cases `${cases}`.
const HOLDING: &str = r#"
induct /E: pub Type
end

induct /R(X: Type): pub Type
${cases}
end
"#;

/// `P(X)`, which holds an `R(X)` of another unit.
const PASSING_ON: &str = r#"
induct /P(X: Type): pub Type
| p(r: #{node = InductType} /R(X))
end
"#;

/// `D`, which holds a `P(D)` of another unit.
const HOLDING_ITSELF: &str = r#"
induct /D: pub Type
| d(p: #{node = InductType} /P(#{node = InductType} /D()))
end
"#;

/// A family's vector moves while its text does not, and what composed through it is judged again. `P` holds an `R` of the unit beneath it and `D` a `P` of itself, each compiled again over itself. Where `R` comes to hold a function out of its parameter, `P` answers a vector it did not and stands, and `D` reaches itself to the left of an arrow and is refused. The control gives `R` a second case that holds its parameter as the first does, and both stand.
#[test]
fn a_vector_that_moved_with_another_units_family_reaches_what_composed_through_it() {
    let holding = |cases: &str| already_judged(&read_module(&fill!(HOLDING, cases)));
    let first = holding("| r(x: X)");
    let passing = already_judged_over(&versioned(read_module(PASSING_ON)), &first.globals());
    let itself = already_judged_over(
        &versioned(read_module(HOLDING_ITSELF)),
        &mounted(&[&first, &passing]),
    );
    let after = |cases: &str| {
        let now = holding(cases);
        let passing = as_filed(passing.again(&now.globals()));

        itself
            .again(&mounted(&[&now, &passing]))
            .refusals()
            .to_vec()
    };

    let verdicts = after("| r(f: (x: X) -> #{node = InductType} /E())");
    assert!(
        refuses(&verdicts, Some("D"), |error| matches!(
            error,
            Error::NotPositive { .. }
        )),
        "`D` was kept on the vector `P` answered before: {verdicts:?}",
    );
    assert_eq!(after("| r(x: X)\n| s(x: X)"), Vec::new());
}

/// `True`, which `qed()` proves, and `False`, which nothing does.
const TRUTHS: &str = r#"
induct /True: pub Prop
| qed()
end

induct /False: pub Prop
end
"#;

/// A name another unit declared, then the unit itself, and then a third unit, is held to no digest of the first: what was read of it as another unit's is forgotten where it is the unit's own, so a proof made over its own is asked again once it is not. `Q` is `False` in the first unit and `s` reads it; the unit then declares `Q` as `True` and proves `t` of it; `Q` is then a third unit's, `False` again, and digests as the first unit's did. The control reads nothing of the first.
#[test]
fn a_name_that_left_its_unit_and_came_back_from_another_is_read_anew() {
    let truths = already_judged(&read_module(TRUTHS));
    let beside = |text: &str| already_judged_over(&read_module(text), &truths.globals());
    let nothing = "\ndef /k: #NatType =\n    0;\n";
    let first = beside("\ndef /Q: Prop =\n    #{node = InductType} /False();\n");
    let without = beside(nothing);
    let third = beside(
        "\ndef /Q: Prop =\n    #{node = InductType} /False();\n\ndef /m: #NatType =\n    0;\n",
    );
    let kept_from = |reading: &str| {
        let reader = already_judged_over(&read_module(reading), &mounted(&[&truths, &first]));
        let own = as_filed(reader.edited(
            &read_module(
                "\ndef /Q: Prop =\n    #{node = InductType} /True();\n\ndef /t: /Q =\n    #{node = Variant} /True/qed();\n",
            ),
            &mounted(&[&truths, &without]),
        ));

        own.edited(&own.alone("t"), &mounted(&[&truths, &without, &third]))
            .refusals()
            .to_vec()
    };

    for reading in [
        "\ndef /s: (x: /Q) -> #{node = InductType} /False() =\n    (x: /Q) => x;\n",
        "\ndef /s: #NatType =\n    1;\n",
    ] {
        let verdicts = kept_from(reading);
        assert!(
            refuses(&verdicts, Some("t"), |error| matches!(
                error,
                Error::Mismatch { .. }
            )),
            "`t` stands over a `Q` that is `False`, after `{reading}`: {verdicts:?}",
        );
    }
}

/// `Box.{u} : Type (u + 1) | box(T : Type u)`, its entry carrying `${variance}` for its level, which is invariant in truth.
const BOX: &str = r#"
#{universe_context = {parameter_count = 1}, variances = [${variance}]}
induct /Box: pub #{level = u + 1} Type
| box(T: #{level = u} Type)
end
"#;

/// `Held.{u} : Type (u + 1) | c(x : Box.{u})`, its entry carrying `Irrelevant` for its level.
const HELD_IN_A_BOX: &str = r#"
#{universe_context = {parameter_count = 1}, variances = [Irrelevant]}
induct /Held: pub #{level = u + 1} Type
| c(x: #{node = InductType, universes = {levels = [u]}} /Box())
end
"#;

/// The variance vector a mounted family answers by is its record's too: an irrelevance `Held` carries is denied over a `Box` whose entry carries the same lie beside the record its honest walk filed.
#[test]
fn a_mounted_family_answers_by_the_variances_its_record_files() {
    let honest = walked(&read_module(&fill!(BOX, variance = "Invariant")))
        .certification()
        .clone();
    let lying = AlreadyJudged::with(&read_module(&fill!(BOX, variance = "Irrelevant")), &honest);
    let verdicts = text_refusals_over(HELD_IN_A_BOX, &lying.globals());

    assert!(
        refuses(&verdicts, Some("Held"), |error| {
            *error
                == Error::VarianceDenied {
                    name: global("Held"),
                    level: 0,
                }
        }),
        "{verdicts:?}",
    );
}

/// `alias : Type = Nat`, as a unit in scope holds it, with `${decorator}` stating its mark and the sort its value inhabits.
const ALIAS: &str = r#"
${decorator}
def /alias: Type =
    #NatType;
"#;

/// What the walk says of `text` over [`ALIAS`] at `decorator`, mounted beside the record a walk over the undecorated unit files: what `decorator` states of the alias is bytes no walk wrote, mounted as a forger would, so what the mount reads of a mark is seen.
fn over_the_alias(text: &str, decorator: &str) -> Vec<Refusal> {
    let unit = read_module(&fill!(ALIAS, decorator));
    let record = walked(&read_module(&fill!(ALIAS, decorator = "")))
        .certification()
        .clone();

    text_refusals_over(text, &AlreadyJudged::with(&unit, &record).globals())
}

/// Whether `verdicts` is `symbol`'s refusal as a mismatch, and nothing else.
fn only_mismatched(verdicts: &[Refusal], symbol: &str) -> bool {
    matches!(
        verdicts,
        [Refusal { name: Some(refused), error: Error::Mismatch { .. } }] if *refused == global(symbol)
    )
}

/// `three : alias = 3`.
const THREE: &str = r#"
def /three: /alias =
    3;
"#;

/// A definition's mark is read where its unit is mounted, as it is where a walk brings the definition into scope. `alias : Type = Nat` is no proof, and a walk over its unit refuses the mark; mounted by hand with the mark on, it is a constant, and `three : alias = 3` is refused where the unmarked unit has it accepted. The lie is what makes the reading visible: of a real proof no judgment asks anything its body would answer.
#[test]
fn a_mounted_definition_marked_a_proof_unfolds_to_nothing() {
    assert_eq!(over_the_alias(THREE, ""), Vec::new());

    let verdicts = over_the_alias(THREE, "#{proof = true}");
    assert!(
        only_mismatched(&verdicts, "three"),
        "a mounted definition marked a proof was unfolded: {verdicts:?}",
    );
}

/// `Idx : (i : alias) -> Type 0` with no constructor, since the coercion needs the comparison of two indices and no inhabitant, and `coerce : (x : alias, y : alias, v : Idx(y)) -> Idx(x) = (x, y, v) => v`.
const COERCE: &str = r#"
induct /Idx: (i: /alias) -> pub Type
end

def /coerce: (x: /alias, y: /alias, v: #{node = InductType} /Idx()(y)) ->
    #{node = InductType}
    /Idx()(x) =
    (x: /alias, y: /alias, v: #{node = InductType} /Idx()(y)) => v;
"#;

/// A definition's mark withholds the sort its value inhabits with its body, as `define_as_stated` writes the two together: a reader that took one and not the other would hold a definition in scope otherwise than the walk that judged it.
///
/// `alias : Type = Nat` carries `Prop 0` as the sort its value inhabits, which no walk over its unit states, the walk stating the sort its own reading of the value finds — the forgery that makes the reading visible, since of an honest statement the published sort is the one reduction reaches anyway. Published, it makes `alias` a proposition to the irrelevance gate (`declared_into_prop`), and `coerce` is admitted, two inhabitants of `Nat` being one. Marked a proof, the definition publishes no sort, so `alias` reads at `Type 0` and the coercion is the `Mismatch` it should be — as it is where the unit states no sort at all.
#[test]
fn a_mounted_definition_marked_a_proof_publishes_no_value_sort() {
    assert_eq!(over_the_alias(COERCE, "#{value_sort = Prop}"), Vec::new());

    for withheld in ["#{proof = true, value_sort = Prop}", ""] {
        let verdicts = over_the_alias(COERCE, withheld);
        assert!(
            only_mismatched(&verdicts, "coerce"),
            "a mounted definition published a value sort no reader may have: {verdicts:?}",
        );
    }
}
