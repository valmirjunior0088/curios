//! Each judgment of the walk spends a budget of its own.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_common::{Authored, fill},
    curios_core::{Category, Cost, Global, ReduceError, Variance},
};

/// `Alias : Type = Good`, `Spin : Type` a group that descends from a billion to `Nat`, `spent : Spin = 0`, which runs a judgment out unfolding `Spin`, and last `Good`, whose one case holds an `Alias`. A group that does not descend would spend nothing: it unfolds to nothing.
const SPENT_BESIDE_AN_ALIASED_PAYLOAD: &str = r#"
def /Alias: Type =
    #{node = InductType} /Good();

#{rec = /x}
def /x: (n: #NatType) -> Type =
    (n2: #NatType) =>
        #{goal = Type}
        match n2
        | 0 => #NatType
        | k + 1 => /x(k)
        end;
def /Spin: Type =
    /x(1000000000);

def /spent: /Spin =
    0;

induct /Good: pub Type
| c(x: /Alias)
end
"#;

/// `Count.{u} : (X : Type u) -> Nat`, two list folds nested over `${list}` that reach `0` in as many steps as its length squared, and `Held.{u} : (i : Nat) -> Type u` whose one case targets `Count(Nat)`: a variance walk reads the index by reducing it, which costs as much as the folds. A recursive call is its own weak-head form, so only a fold over a literal costs the walk its steps.
const HELD_AT_A_COUNTED_INDEX: &str = r#"
#{universe_context = {parameter_count = 1}}
def /Count: (X: #{level = u} Type) -> #NatType =
    (X: #{level = u} Type) => #ListFold(#NatType, #NatType, ${list}, 0, (a: #NatType, b: #NatType) => #ListFold(#NatType, #NatType, ${list}, b, (c: #NatType, d: #NatType) => #NatAdd(d, c)));

#{universe_context = {parameter_count = 1}}
induct /Held: (i: #NatType) -> pub #{level = u} Type
| hold(): ((#{universes = {levels = [u]}} /Count)(#NatType))
end
"#;

/// `Absurd`, a proposition with no value, and `bad : Absurd` a group of one that names itself.
const A_LOOP_WITH_NO_VALUE: &str = r#"
induct /Absurd: pub Prop
end

#{rec = /bad}
def /bad: #{node = InductType} /Absurd() =
    /bad;
"#;

fn good() -> Global {
    Global::Authored(Authored::from(["Good"]))
}

fn spent() -> Global {
    Global::Authored(Authored::from(["spent"]))
}

/// Strict positivity is judged on a budget of its own, not on what the item judged before it left.
///
/// `spent` spends everything it has: checking `0` against `Spin` unfolds it a billion times. `Good`'s payload is `Alias`, which the analysis has to unfold to read the strict occurrence of `Good` behind it. `Good`'s former is the module's last item, so its entry is accepted once every other item has been judged: on `spent`'s leftover the unfold would be refused, the alias read at `Mixed`, and `Good` refused for a budget it never spent.
///
/// `spent`'s own exhaustion is the control: without it the leftover would be most of a budget, and the fixture would pass whether or not positivity restores one.
#[test]
fn positivity_is_judged_on_its_own_budget() {
    let verdicts = text_certified_within(SPENT_BESIDE_AN_ALIASED_PAYLOAD, 100_000).into_refusals();

    assert!(
        verdicts.iter().any(|verdict| verdict.name == Some(spent())
            && matches!(verdict.error, Error::Reduce(ReduceError::Exhausted { .. }))),
        "the control stopped holding: `spent` must spend its whole budget: {verdicts:?}",
    );
    assert!(
        verdicts.iter().all(|verdict| verdict.name != Some(good())),
        "`Good` is strictly positive, and was judged on what `spent` left: {verdicts:?}",
    );
}

fn held() -> Global {
    Global::Authored(Authored::from(["Held"]))
}

/// How long each of a costly `Count`'s two lists is, whose square is the steps it takes to unfold, and a budget that types the module and stops short of them: four frames, which buy the levels its types are classified at.
const COSTLY: usize = 142;
const BETWEEN: u64 = 4 * Cost::FRAME.get();

/// A variance walk the budget cuts short is refused for the budget, so it files no vector, a refused walk filing no record: a reduction the budget refuses reads its term as holding every level it carries, so what the walk computed past it may be the budget's and not the declaration's.
///
/// Two controls hold the budget to the walk alone. The same module with a count that unfolds in a step is accepted on the short budget, so typing fits it, and the costly one is accepted on a budget that runs the folds; each files `Held` irrelevant in its level, which its constructor's target does not hold once `Count` is unfolded.
#[test]
fn a_variance_walk_the_budget_cuts_short_is_refused_and_files_no_vector() {
    let certified = |side: usize, budget: u64| {
        let list = fill!(
            "#List(#NatType, [${zeros}])",
            zeros = vec!["0"; side].join(", ")
        );

        text_certified_within(&fill!(HELD_AT_A_COUNTED_INDEX, list), budget)
    };
    let irrelevant = Some(&[Variance::Irrelevant][..]);

    let cheap = certified(1, BETWEEN);
    assert_eq!(
        cheap.refusals(),
        Vec::new(),
        "the control stopped holding: the short budget must type the module"
    );
    assert_eq!(cheap.variances(&held()), irrelevant);

    let cut = certified(COSTLY, BETWEEN);
    assert!(
        cut.refusals().len() == 1
            && cut.refusals()[0].name == Some(held())
            && matches!(
                cut.refusals()[0].error,
                Error::Reduce(ReduceError::Exhausted { .. })
            ),
        "the walk must run out, and nothing else: {:?}",
        cut.refusals(),
    );

    let whole = certified(COSTLY, 1_000_000);
    assert_eq!(whole.refusals(), Vec::new());
    assert_eq!(whole.variances(&held()), irrelevant);
}

/// No budget opens a window on a loop that states no value of its type. Acceptance is upward closed in the budget ([the soundness board](../../../documentation/design/soundness/the-soundness-board.md)'s third boundary), so what has to be held is the other direction: a budget too small to judge the group refuses it for the budget, rather than finding nothing to refuse.
///
/// [`A_LOOP_WITH_NO_VALUE`] is `rec bad : Absurd = bad`, refused for the value it does not state. Every budget from one step up must refuse it, and the largest must refuse it by the rule rather than by the budget.
#[test]
fn no_budget_accepts_a_loop_at_a_type_with_no_value() {
    let mut by_the_rule = 0;
    for budget in [1, 2, 10, 100, 1_000, 10_000, 1_000_000] {
        let verdicts = text_certified_within(A_LOOP_WITH_NO_VALUE, budget).into_refusals();
        assert!(
            !verdicts.is_empty(),
            "at a budget of {budget} the walk found nothing to refuse: {verdicts:?}",
        );
        if refuses(&verdicts, Some("bad"), |error| {
            matches!(error, Error::NoValue { .. })
        }) {
            by_the_rule += 1;
        }
    }
    assert!(
        by_the_rule > 0,
        "no budget in the sweep reached the rule's own refusal, so the sweep says nothing about it",
    );
}

/// `lemma` at a recursion that does not descend, as a proof.
const THE_PROOF_PAST_A_RECURSION: &str = r#"
#{rec = /spin, inhabitant = () => (u: {}) => 0}
def /spin: (u: {}) -> #NatType =
    (u2: {}) => /spin(u2);

def /past: #{node = InductType} /Q()(0) =
    /lemma(/spin(()));
"#;

/// A group accepted at a budget states its members proofs as it does at a larger one, so what reads one is judged alike at both: a spend refused while a member's type is asked refuses the group, and is never read as no proof. Held at the least budget that accepts the group.
#[test]
fn a_group_accepted_states_its_proofs_as_a_larger_budget_does() {
    const LARGE: u64 = 4 * BUDGET;

    let (mut refused, mut least) = (0, LARGE);
    while least - refused > 1 {
        let middle = refused + (least - refused) / 2;
        match text_certified_within(A_PROOF_BESIDE_A_COSTLY_MEMBER, middle)
            .refusals()
            .is_empty()
        {
            true => least = middle,
            false => refused = middle,
        }
    }
    let told = |reader: &str, budget| {
        let module = fill!(
            "${group}${reader}",
            group = A_PROOF_BESIDE_A_COSTLY_MEMBER,
            reader
        );
        text_certified_within(&module, budget).into_refusals()
    };

    for budget in [least, LARGE] {
        assert_eq!(
            member_proofs(
                text_certified_within(A_PROOF_BESIDE_A_COSTLY_MEMBER, budget).declarations(),
                "lemma"
            ),
            [false, true, true],
            "{budget}"
        );
    }
    for budget in [least, LARGE] {
        assert_eq!(
            told(THE_PROOF_PAST_A_RECURSION, budget),
            Vec::new(),
            "{budget}"
        );
    }
}

/// `Same(x, y)`, which `same` proves of one byte string, and `/moved`, which claims it of `levels` lines over a run of sixty-five bytes, each naming the one before twice, with one more byte before them and after them.
fn a_byte_moved_past(levels: usize) -> String {
    let mut module = fill!(
        r#"
induct /Same: (x: #BytesType, y: #BytesType) -> pub Prop
| same(x: #BytesType): (x, x)
end
def /a0: #BytesType =
    0x[${run}];
"#,
        run = vec!["0x07"; 65].join(", ")
    );
    for below in 0..levels {
        module.push_str(&fill!(
            "def /a${line}: #BytesType =\n    #BytesConcat([/a${below}, /a${below}]);\n",
            line = below + 1,
            below
        ));
    }
    module.push_str(&fill!(
        r#"def /moved: #{node = InductType} /Same()(#BytesConcat([0x[0x07], /a${levels}]), #BytesConcat([/a${levels}, 0x[0x07]])) =
    #{node = Variant} /Same/same(#BytesConcat([0x[0x07], /a${levels}]));
"#,
        levels
    ));

    module
}

/// Two byte strings with no part at one place are read generator by generator, and the certifier alone counts what it reads: at ten lines they are one inside the suite's budget, and at eighteen, whose reading is three times it, the claim is refused for the budget and for nothing else.
#[test]
fn a_reading_of_two_sequences_is_ended_by_the_budget() {
    assert_eq!(
        text_certified_within(&a_byte_moved_past(10), BUDGET).refusals(),
        Vec::new()
    );

    let verdicts = text_certified_within(&a_byte_moved_past(18), BUDGET).into_refusals();
    assert!(
        verdicts.len() == 1
            && refuses(&verdicts, Some("moved"), |error| matches!(
                error,
                Error::Reduce(ReduceError::Exhausted { .. })
            )),
        "{verdicts:?}"
    );
}

/// `f`, in whose arms `/a(5)` is held to `k + 1` and `/b(5)` to `j + 1`, two calls nothing unfolds, and `k` is solved to `p(/a(5))` and `j` to `p(/b(5))`, claiming that `k` is `${claimed}`.
const TWO_NUMBERS_LED_ROUND: &str = r#"
induct /Same: (#NatType, #NatType) -> pub Prop
| same(x: #NatType): (x, x)
end

#{rec = /a, inhabitant = () => (n: #NatType) => 0}
def /a: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | j + 1 => /a(#NatAdd(j, 2)) end;

#{rec = /b, inhabitant = () => (n: #NatType) => 0}
def /b: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | j + 1 => /b(#NatAdd(j, 3)) end;

def /f: (p: (n: #NatType) -> #NatType, w: (k: #NatType) -> #{node = InductType} /Same()(k, p(/a(5))), u: (j: #NatType) -> #{node = InductType} /Same()(j, p(/b(5)))) -> #{node = InductType} /Same()(0, 0) =
    (p: (n: #NatType) -> #NatType, w: (k: #NatType) -> #{node = InductType} /Same()(k, p(/a(5))), u: (j: #NatType) -> #{node = InductType} /Same()(j, p(/b(5)))) =>
        #{goal = #{node = InductType} /Same()(0, 0)}
        match /a(5) | 0 => /Same/same(0) | k + 1 => #{goal = #{node = InductType} /Same()(0, 0)}
            match /b(5) | 0 => /Same/same(0) | j + 1 => #{goal = #{node = InductType} /Same()(0, 0), cases = {family = /Same, stated = #{node = InductType} /Same()(k, p(/a(5)))}}
                match w(k) | same(x) => #{goal = #{node = InductType} /Same()(0, 0), cases = {family = /Same, stated = #{node = InductType} /Same()(j, p(/b(5)))}}
                    match u(j) | same(x) => let e: #{node = InductType} /Same()(k, ${claimed}) = /Same/same(k); /Same/same(0) end end end end;
"#;

/// A comparison the equations in force lead back to itself is ended by what its depth costs, and not by its steps, which would let it nest a thousand times as deep. The control is the same module where the two sides are one.
#[test]
fn a_comparison_led_round_is_ended_by_its_depth() {
    let verdicts = |claimed: &str| {
        text_certified_within(
            &fill!(TWO_NUMBERS_LED_ROUND, claimed),
            64 * Cost::FRAME.get(),
        )
        .into_refusals()
    };

    assert_eq!(verdicts("k"), Vec::new());

    let refused = verdicts("j");
    assert!(
        refuses(&refused, Some("f"), |error| matches!(
            error,
            Error::Reduce(ReduceError::Exhausted {
                category: Category::Depth,
                ..
            })
        )),
        "{refused:?}"
    );
}
