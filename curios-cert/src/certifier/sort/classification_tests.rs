//! The sort a type is classified at: intrinsics, universes, nominals, functions and records, a hypothesis and an instance, and the shapes refused rather than guessed.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_analysis::Erased,
    curios_common::fill,
    curios_core::{Category, Cost, GroundSort, Level, ReduceError, UniverseContext},
};

/// `P : Prop` and `D : Type`, each a family with no case: a base type at a known sort, which only the registry can say a nominal type is.
const BASES: &str = r#"
induct /P: pub Prop
end

induct /D: pub Type
end
"#;

#[test]
fn an_intrinsic_type_sits_at_level_zero() {
    let mut certifier = certifier();

    assert_eq!(
        sort_of(&mut certifier, &term("#NatType")),
        Ok(GroundSort::Type(Level::zero())),
    );
}

/// `Type u : Type (u + 1)`, and `Prop u : Type (u + 1)` beside it. Both are the sort of a universe, not the universe itself.
#[test]
fn a_universe_is_one_level_above_itself() {
    let mut certifier = certifier();

    assert_eq!(
        sort_of(&mut certifier, &term("Type")),
        Ok(GroundSort::Type(
            Level::zero().succ().expect("level zero succeeds")
        )),
    );
    assert_eq!(
        sort_of(&mut certifier, &term("Prop")),
        Ok(GroundSort::Type(
            Level::zero().succ().expect("level zero succeeds")
        )),
    );
}

#[test]
fn a_nominal_types_sort_is_the_one_its_declaration_states() {
    let mut certifier = certifier();
    declared(&mut certifier, BASES);

    assert_eq!(
        sort_of(&mut certifier, &term("#{node = InductType} /P()")),
        Ok(GroundSort::Prop(Level::zero()))
    );
    assert_eq!(
        sort_of(&mut certifier, &term("#{node = InductType} /D()")),
        Ok(GroundSort::Type(Level::zero())),
    );
}

/// Π into a proposition is a proposition however large its domain, which is what makes `(n : Nat) -> P(n)` erasable.
#[test]
fn a_function_into_a_proposition_is_a_proposition() {
    let mut certifier = certifier();
    declared(&mut certifier, BASES);

    let pi = term("(n: #NatType) -> #{node = InductType} /P()");

    assert_eq!(
        sort_of(&mut certifier, &pi),
        Ok(GroundSort::Prop(Level::zero()))
    );
}

#[test]
fn a_function_into_data_takes_the_join_of_its_parts() {
    let mut certifier = certifier();

    let pi = term("(n: #NatType) -> #NatType");

    assert_eq!(
        sort_of(&mut certifier, &pi),
        Ok(GroundSort::Type(Level::zero()))
    );
}

/// A record of nothing but propositions is a proposition — but the *empty* record is unit, not a proposition. It is what an effect returns, so calling it a proposition would erase a value the program still needs.
#[test]
fn a_record_of_propositions_is_a_proposition_but_the_empty_one_is_unit() {
    let mut certifier = certifier();
    declared(&mut certifier, BASES);

    let all_props = term("{a: #{node = InductType} /P(), b: #{node = InductType} /P()}");
    assert_eq!(
        sort_of(&mut certifier, &all_props),
        Ok(GroundSort::Prop(Level::zero()))
    );

    assert_eq!(
        sort_of(&mut certifier, &term("{}")),
        Ok(GroundSort::Type(Level::zero()))
    );
}

/// One relevant field is enough to make the whole record relevant: its inhabitants are distinguishable, so irrelevance must not apply.
#[test]
fn one_relevant_field_makes_a_record_relevant() {
    let mut certifier = certifier();
    declared(&mut certifier, BASES);

    let mixed = term("{a: #{node = InductType} /P(), b: #NatType}");

    assert_eq!(
        sort_of(&mut certifier, &mixed),
        Ok(GroundSort::Type(Level::zero()))
    );
}

/// A list *of* proofs is not a proposition: it has a length, so two lists are distinguishable even when their elements are not.
#[test]
fn a_list_of_proofs_is_not_a_proposition() {
    let mut certifier = certifier();
    declared(&mut certifier, BASES);

    let list = term("#ListType(#{node = InductType} /P())");

    assert_eq!(
        sort_of(&mut certifier, &list),
        Ok(GroundSort::Type(Level::zero()))
    );
}

/// The type of a hypothesis is read off the binder it was opened at, which is how a `Prop`-typed variable is recognized as a proof.
#[test]
fn a_hypothesis_takes_the_sort_of_the_type_it_was_opened_at() {
    let mut certifier = certifier();

    // `h : Prop`: the hypothesis names a proposition, so its sort is the universe it was opened at.
    let (_, hypothesis) = opened(&mut certifier, "(h: Prop) => h");
    let sort = sort_of(&mut certifier, &hypothesis);

    assert_eq!(sort, Ok(GroundSort::Prop(Level::zero())));
}

/// A slot of a record and an application of a function, each at a type a recursive member's call comes to, are typed as typing reads them, the call forced to the former it unfolds to: weak-head form keeps such a call folded, and neither would have a type. The elaborator's twin, in `curios-elab`'s `convert/neutral/tests.rs`, shares the name.
#[test]
fn a_slot_of_a_recursive_members_call_is_typed() {
    let mut certifier = certifier();
    // `/Record(1)` and `/Function(1)`, over `F(n) = match n | 0 => ${former} | pred + 1 => F(pred) end`.
    for (name, former) in [
        ("Record", "{a: #NatType, b: {}}"),
        ("Function", "(x: #NatType) -> #NatType"),
    ] {
        declared(
            &mut certifier,
            &fill!(
                "#{rec = /${name}}\ndef /${name}: (n: #NatType) -> Type = (n: #NatType) => #{goal = Type} match n | 0 => ${former} | pred + 1 => /${name}(pred) end;",
                name,
                former
            ),
        );
    }
    let [slot, applied] = under(
        &mut certifier,
        "r: /Record(1), f: /Function(1)",
        "r.0, f(0)",
    );

    for neutral in [slot, applied] {
        assert_eq!(
            synth_neutral(&mut certifier, &neutral),
            Ok(Some(term("#NatType"))),
        );
    }
}

/// Refusing beats guessing: an unregistered nominal type has no sort the certifier can determine, and inventing one is the unsound direction.
#[test]
fn an_unregistered_nominal_type_is_refused_rather_than_guessed() {
    let mut certifier = certifier();

    assert_eq!(
        sort_of(&mut certifier, &term("#{node = InductType} /Missing()")),
        Err(Error::Undeclared(nominal("Missing"))),
    );
}

/// An intrinsic *value* is not a type, so nothing classifies it — again a refusal rather than a default.
#[test]
fn a_value_in_type_position_is_refused() {
    let mut certifier = certifier();

    assert!(matches!(
        sort_of(&mut certifier, &term("true")),
        Err(Error::Unclassified(_)),
    ));
}

// === The `Instance` arm, which reads its levels ==========================
//
// `sort_of` classifies a universe instance as the neutral it is, at the levels the occurrence states. `step_instance` leaves an `Instance` stuck only over a global declared without a body, while every defined scheme instantiates its body at the instance before the arm can see it.

/// A defined scheme never reaches the arm: `step_instance` instantiates its body at the stated instance first, so the sort lands at the *instance's* level — the second clause of the entry's Assumes, probed at the sort. `A<u> : Type (u + 1) = Type u` at `u := 1` classifies as `Type 2`, with no scheme parameter surviving to be captured.
#[test]
fn a_universe_instance_over_a_defined_scheme_classifies_at_the_instances_level() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "#{universe_context = {parameter_count = 1}}\ndef /A: #{level = u + 1} Type = #{level = u} Type;",
    );

    let two = Level::constant(2);

    assert_eq!(
        sort_of(&mut certifier, &term("#{universes = {levels = [1]}} /A")),
        Ok(GroundSort::Type(two)),
    );
}

/// The one route that brings a scheme head to the arm — a polymorphic global declared without a body, a permanent neutral — classifies at the instance's level, as [`synth_neutral`](super::synth_neutral) reads the same head inside a spine: `A<u> : Type (u + 1)` is `Type 1` at `u := 0` and `Type 2` at `u := 1`. A classification that dropped the levels would answer the scheme's own sort with its parameter still in it, one answer for both instances. Nothing on the compile path declares a bodiless global — the module walk `define`s every item with its real body, and a unit in scope answers with the body of every `Let` and `Rec` — so only [`Certifier::declare`] builds this state, and no text writes it.
#[test]
fn a_universe_instance_over_a_bodiless_scheme_classifies_at_the_instances_level() {
    let mut certifier = certifier();
    certifier
        .declare(
            &nominal("A"),
            &term("#{level = u + 1} Type"),
            &UniverseContext {
                parameter_count: 1,
                quality_count: 0,
                constraints: Vec::new(),
            },
        )
        .expect("a name is declared once");

    assert_eq!(
        sort_of(&mut certifier, &term("#{universes = {levels = [0]}} /A")),
        Ok(GroundSort::Type(Level::constant(1))),
    );
    assert_eq!(
        sort_of(&mut certifier, &term("#{universes = {levels = [1]}} /A")),
        Ok(GroundSort::Type(Level::constant(2))),
    );
}

// === A proposition known by its head ====================================
//
// `sort_of` answers `Prop` for an application of a declaration that lands there before it reduces anything, and takes no other head's word. The fixtures below hold the answer, that nothing is run for it, and what it declines.

/// `F : (Nat) -> ${sort}`, defined as a function that decides something of its argument before it answers `${body}` either way: applied, it is no type former, and reducing the application evaluates the argument.
const FAMILY: &str = r#"
def /F: (n: #NatType) -> ${sort} =
    (n: #NatType) =>
        #{goal = ${sort}}
        match #NatLe(#NatAdd(n, 1), 10)
        | false => ${body}
        | true => ${body}
        end;
"#;

/// An argument no budget this file's certifiers hold could reduce: a tower of powers, which the family's application would evaluate before it applied.
const UNAFFORDABLE: &str = "#NatPow(10, #NatPow(10, 10))";

/// An application of a definition declared into `Prop` is a proposition, and nothing is run to learn it: its argument is one the budget cannot reduce, and the question is answered.
#[test]
fn an_application_of_a_declaration_into_prop_is_a_proposition_unreduced() {
    let mut certifier = certifier();
    declared(&mut certifier, BASES);
    declared(
        &mut certifier,
        &fill!(FAMILY, sort = "Prop", body = "#{node = InductType} /P()"),
    );
    let applied = term(&fill!("/F(${UNAFFORDABLE})", UNAFFORDABLE));

    assert_eq!(
        sort_of(&mut certifier, &applied),
        Ok(GroundSort::Prop(Level::zero()))
    );
    assert_eq!(
        erased_half(&mut certifier, &applied),
        Ok(Some(Erased::Proof))
    );
}

/// A term at an application of a definition declared into `Type` is kept, and nothing is run to learn it, where no arm of the definition is a sort: whichever arm the argument selects, the type is no proposition and no sort. Where an arm is one, a term there may be a type, and the argument is run to tell.
#[test]
fn a_term_at_an_application_of_a_declaration_into_type_is_kept_unreduced() {
    let half = |sort: &str, body: &str| {
        let mut certifier = certifier();
        declared(&mut certifier, &fill!(FAMILY, sort, body));

        erased_half(
            &mut certifier,
            &term(&fill!("/F(${UNAFFORDABLE})", UNAFFORDABLE)),
        )
    };

    assert_eq!(half("Type", "#NatType"), Ok(None));
    assert!(
        matches!(
            half("#{level = 1} Type", "Type"),
            Err(Error::Reduce(ReduceError::Exhausted { .. }))
        ),
        "the argument was not run",
    );
}

/// The universe a declaration answers is read forced, so an application of one declared into `Prop` through a recursive call is a proposition unreduced as well: its argument is one the budget cannot reduce, and the question is answered.
#[test]
fn an_application_of_a_declaration_into_a_computed_prop_is_a_proposition_unreduced() {
    let mut certifier = certifier();
    declared(&mut certifier, BASES);
    declared(
        &mut certifier,
        "#{rec = /L}\ndef /L: (n: #NatType) -> #{level = 1} Type = (n: #NatType) => #{goal = #{level = 1} Type} match n | 0 => Prop | pred + 1 => /L(pred) end;",
    );
    declared(
        &mut certifier,
        &fill!(FAMILY, sort = "/L(1)", body = "#{node = InductType} /P()"),
    );

    assert_eq!(
        sort_of(
            &mut certifier,
            &term(&fill!("/F(${UNAFFORDABLE})", UNAFFORDABLE))
        ),
        Ok(GroundSort::Prop(Level::zero()))
    );
}

/// A declaration into `Type` is reduced as before: its reduct says its level, and the argument is run to reach it.
#[test]
fn an_application_of_a_declaration_into_type_is_classified_by_its_reduct() {
    let mut certifier = certifier();
    declared(&mut certifier, BASES);
    declared(
        &mut certifier,
        &fill!(FAMILY, sort = "Type", body = "#{node = InductType} /D()"),
    );

    assert_eq!(
        sort_of(&mut certifier, &term("/F(3)")),
        Ok(GroundSort::Type(Level::zero())),
    );
    assert!(
        matches!(
            sort_of(
                &mut certifier,
                &term(&fill!("/F(${UNAFFORDABLE})", UNAFFORDABLE))
            ),
            Err(Error::Reduce(ReduceError::Exhausted { .. }))
        ),
        "the argument was not run",
    );
}

/// Depth is bought with stack: a tower of negations five thousand deep is classified on the default test-thread stack, where the walk descends into a Π's domain to classify it and the memo is written only where each classification returns. Each level is a frame the budget pays for, so the certifier is given two frames a level.
///
/// What this guards is the shape `.claude/rules/rust.md` asks of every walk over data-shaped depth. A sort walk that recursed natively would die on the segment it was entered on rather than refuse, and the soundness board requires the implementation to fail closed — a stack overflow is acceptable only where it refuses.
#[test]
fn a_tower_of_negations_is_classified_on_the_default_stack() {
    const DEPTH: u32 = 5_000;
    let mut certifier = Certifier::new(2 * u64::from(DEPTH) * Cost::FRAME.get());
    declared(&mut certifier, "induct /False: pub Prop\nend");

    let falsehood = "#{node = InductType} /False()";
    let tower = (0..DEPTH).fold(falsehood.to_string(), |tower, _| {
        fill!("((x: ${tower}) -> ${falsehood})", tower, falsehood)
    });

    assert!(
        matches!(
            sort_of(&mut certifier, &term(&tower)),
            Ok(GroundSort::Prop(_))
        ),
        "a Π into a proposition is a proposition at every depth",
    );
}

/// A type that unfolds to a list of itself runs the budget out on the levels its classification descends: a list's sort is its element's, `b`'s reduct is `List(b)` again, and every reduction after the first is a memo hit, which spends nothing. Curios/Core meets such a member where a sibling is checked at it (`rec b: Type = #ListType(b) and c: b = #List(b, [])`), which the elaborator's own budget refuses before the certifier sees it.
#[test]
fn a_type_that_unfolds_to_a_list_of_itself_runs_the_budget_out() {
    let mut certifier = certifier();
    declared(&mut certifier, "#{rec = /B}\ndef /B: Type = #ListType(/B);");

    assert!(matches!(
        sort_of(&mut certifier, &term("/B")),
        Err(Error::Reduce(ReduceError::Exhausted {
            category: Category::Depth,
            ..
        })),
    ));
}

/// An index no scope binds names no binder to read a type off, so the lookup a stuck spine's sort is read through answers nothing and the sort is refused, never aborted on.
#[test]
fn a_bound_index_is_refused_rather_than_aborted_on() {
    let mut certifier = certifier();

    assert!(matches!(
        sort_of(&mut certifier, &term("#{binding = Bound(0)} _")),
        Err(Error::Unclassified(_)),
    ));
}
