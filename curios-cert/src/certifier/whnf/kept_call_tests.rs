//! What forcing keeps of a chain of calls that ends stuck: the last call whose group the stuck form names, and that form where it names none.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_analysis::test_support::*,
    curios_common::fill,
    curios_core::{Cost, RecGroup, Reducer, Term, looks},
    std::fmt::Write,
};

/// Recursions that answer a call of their own, each a group: `moving` carries an accumulator, `through` hands its match to `pick`, and `both` hands itself to `each`, whose stuck form names the two.
const CALLS: &str = r#"
#{node = Rec, descends = true}
let /moving: (n: #NatType, acc: #NatType) -> #NatType =
    (n: #NatType, acc: #NatType) =>
        #{goal = #NatType}
        match n
        | 0 => acc
        | pred + 1 => /moving(pred, #NatAdd(acc, 1))
        end;
#{node = Rec, descends = true}
let /pick: (n: #NatType, value: #NatType) -> #NatType =
    (n: #NatType, value: #NatType) =>
        #{goal = #NatType}
        match n
        | 0 => value
        | pred + 1 => /pick(pred, value)
        end;
#{node = Rec, descends = true}
let /through: (n: #NatType) -> #NatType =
    (n: #NatType) =>
        /pick(
            0,
            #{goal = #NatType}
            match n
            | 0 => 0
            | pred + 1 => /through(pred)
            end);
#{node = Rec, descends = true}
let /each: (f: (n: #NatType) -> #NatType, n: #NatType) -> #NatType =
    (f: (n: #NatType) -> #NatType, n: #NatType) =>
        #{goal = #NatType}
        match n
        | 0 => 0
        | pred + 1 => #NatAdd(f(pred), /each(f, pred))
        end;
#{node = Rec, descends = true}
let /both: (n: #NatType) -> #NatType =
    (n: #NatType) => /each(/both, n);
"#;

/// `term` forced, and what forcing hands back forced again, which is the same.
fn forced(certifier: &mut Certifier, term: &Term) -> Term {
    let kept = certifier
        .reduce_forced(term.clone())
        .expect("the term forces");
    assert_eq!(
        certifier.reduce_forced(kept.clone()),
        Ok(kept.clone()),
        "forcing what forcing kept hands it back"
    );

    kept
}

/// The group whose call `term` is.
fn group_of(term: &Term) -> Option<RecGroup> {
    term.called_member().map(|(group, _)| group.clone())
}

/// A call whose arms are taken before it sticks is kept where they leave it, its accumulator as they wrote it.
///
/// Mutation-checked: with the first call of a group kept over the last, the first two are apart.
#[test]
fn a_call_is_kept_where_the_arms_it_took_leave_it() {
    let mut certifier = certifier();
    declared(&mut certifier, CALLS);
    let [begun, left, dropped] = under(
        &mut certifier,
        "x: #NatType, y: #NatType",
        "/moving(#NatAdd(x, 2), y), /moving(x, #NatAdd(#NatAdd(y, 1), 1)), /moving(x, y)",
    );

    let kept = forced(&mut certifier, &begun);
    assert!(group_of(&kept).is_some(), "a call is kept: {kept:?}");
    assert_eq!(kept, forced(&mut certifier, &left));
    assert_ne!(kept, forced(&mut certifier, &dropped));
}

/// A recursion that hands its match to another group's function sticks in that function's answer, which names the recursion alone: its own last call is kept, neither the stuck form nor the first call of the chain.
///
/// Mutation-checked: with only the last call unfolded asked after, the stuck form is handed back; with the first call of a group kept over the last, the two are apart.
#[test]
fn a_recursion_stuck_in_another_groups_answer_keeps_its_own_last_call() {
    let mut certifier = certifier();
    declared(&mut certifier, CALLS);
    let [begun, left, picked] = under(
        &mut certifier,
        "x: #NatType",
        "/through(#NatAdd(x, 2)), /through(x), /pick(x, 0)",
    );

    let kept = forced(&mut certifier, &begun);
    assert!(group_of(&kept).is_some(), "a call is kept: {kept:?}");
    assert_ne!(
        group_of(&kept),
        group_of(&forced(&mut certifier, &picked)),
        "the call kept is the recursion's own"
    );
    assert_eq!(kept, forced(&mut certifier, &left));
}

/// Where the stuck form names several groups the chain entered, the call kept is the last unfolded among theirs, whichever is named first.
///
/// Mutation-checked: with the earliest call among them kept, the chain's first call is handed back.
#[test]
fn of_several_groups_a_stuck_form_names_the_last_entered_keeps_its_call() {
    let mut certifier = certifier();
    declared(&mut certifier, CALLS);
    let [begun, entered] = under(
        &mut certifier,
        "x: #NatType",
        "/both(x), /each((n: #NatType) => n, x)",
    );

    let kept = forced(&mut certifier, &begun);
    let entered = forced(&mut certifier, &entered);
    assert!(group_of(&entered).is_some(), "a call is kept: {entered:?}");
    assert_eq!(group_of(&kept), group_of(&entered));
}

/// A chain that ends on a form naming no group it entered has finished its recursion, and the form is its answer.
#[test]
fn a_form_that_names_no_group_entered_is_the_answer() {
    let mut certifier = certifier();
    declared(&mut certifier, CALLS);
    let [finished, picked, answer] = under(
        &mut certifier,
        "y: #NatType",
        "/moving(0, y), /pick(3, y), y",
    );

    assert_eq!(forced(&mut certifier, &finished), answer);
    assert_eq!(forced(&mut certifier, &picked), answer);
}

/// A call nothing unfolds ends its chain and is kept, though an earlier call of its group was unfolded: `down(1)` reaches `held(0)`, whose member is a function only where `x` is known.
///
/// Mutation-checked: with the form the chain ends on asked after whether or not it is a call, `down(0)` is kept.
#[test]
fn a_call_nothing_unfolds_is_kept_over_the_one_that_reached_it() {
    let mut certifier = certifier();
    let (_, chain) = opened(
        &mut certifier,
        r#"(x: #NatType) =>
    #{node = Rec, descends = true}
    (let down: (n: #NatType) -> #NatType =
        (n: #NatType) =>
            #{goal = #NatType}
            match n
            | 0 => held(0)
            | pred + 1 => down(pred)
            end
    and held: (n: #NatType) -> #NatType =
        #{goal = (n: #NatType) -> #NatType}
        match x
        | 0 => (n: #NatType) => n
        | pred + 1 => down
        end;
    down(1))"#,
    );

    let kept = forced(&mut certifier, &chain);
    assert_eq!(
        kept.called_member().map(|(_, member)| member),
        Some(1),
        "`held`'s call is kept: {kept:?}"
    );
}

/// A chain is charged the two handles of a group's entry where it first enters the group, and nothing where it calls in the group again.
///
/// Mutation-checked: with the charge left out, the first call of a group costs what the next does.
#[test]
fn a_chain_is_charged_for_each_group_it_enters_once() {
    let mut certifier = certifier();
    declared(&mut certifier, CALLS);
    let calls: [Term; 3] = under(
        &mut certifier,
        "x: #NatType",
        "/moving(x, 0), /moving(x, 1), /pick(x, 0)",
    );
    let [first, again, other] = calls.map(|call| forced(&mut certifier, &call));
    assert_eq!(group_of(&first), group_of(&again));
    assert_ne!(group_of(&first), group_of(&other));

    let mut calls = Chain::default();
    let [entered, stayed, left] = certifier.reading(|certifier| {
        // A step of no call enters no group. It reduces the body the others step to, which is remembered, so each of theirs is charged for its group alone.
        calls
            .step(certifier, term("0"), term("0"))
            .expect("the step is afforded");

        [first, again, other].map(|call| {
            let before = certifier.consumed().units();
            calls
                .step(certifier, call, term("0"))
                .expect("the step is afforded");

            certifier.consumed().units() - before
        })
    });
    assert_eq!([entered, stayed, left], [Cost::buffer(2).get(), 0, entered]);
}

/// A block whose own tail is the stuck form is kept whole, and one whose tail reaches a call that sticks is that call.
#[test]
fn a_block_is_kept_only_where_its_own_tail_is_stuck() {
    let mut certifier = certifier();
    let down = "let down: (n: #NatType) -> #NatType = (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | pred + 1 => down(pred) end;";
    let [stuck, calling] = under(
        &mut certifier,
        "x: #NatType",
        &fill!(
            "#{node = Rec, descends = true} (${down} #{goal = #NatType} match x | 0 => 0 | pred + 1 => down(pred) end), #{node = Rec, descends = true} (${down} down(#NatAdd(x, 1)))",
            down,
        ),
    );

    assert_eq!(forced(&mut certifier, &stuck), stuck);
    let kept = forced(&mut certifier, &calling);
    assert!(group_of(&kept).is_some(), "a call is kept: {kept:?}");
}

/// `count` functions, each a group that calls the next at zero and the last of which answers its second argument, applied to a stuck form of `size` additions that names none of them.
fn passing(certifier: &mut Certifier, count: usize, size: usize) -> Term {
    let mut definitions = String::new();
    for at in (0..count).rev() {
        let answered = match at + 1 == count {
            true => "value".to_string(),
            false => format!("/pass{}(0, value)", at + 1),
        };
        writeln!(
            definitions,
            "{}",
            fill!(
                "#{node = Rec, descends = true}\nlet /pass${at}: (n: #NatType, value: #NatType) -> #NatType =\n    (n: #NatType, value: #NatType) =>\n        #{goal = #NatType}\n        match n\n        | 0 => ${answered}\n        | pred + 1 => /pass${at}(pred, value)\n        end;",
                at,
                answered,
            )
        )
        .expect("a string takes a line");
    }
    declared(certifier, &definitions);
    let (_, chain) = opened(
        certifier,
        &fill!(
            "(tip: #NatType) => /pass0(0, #{goal = #NatType} match tip | 0 => ${added} | pred + 1 => 0 end)",
            added = added("tip", size),
        ),
    );

    chain
}

/// A call nothing unfolds is handed back as the term forced, an application's and a projection's alike, and never as an equal term built again from its parts.
///
/// Mutation-checked: with either built again where nothing unfolds it, another allocation is handed back.
#[test]
fn a_call_nothing_unfolds_is_handed_back_as_the_term_forced() {
    for text in [
        r#"(x: #NatType) =>
    #{node = Rec, descends = true}
    (let held: (n: #NatType) -> #NatType =
        #{goal = (n: #NatType) -> #NatType}
        match x
        | 0 => (n: #NatType) => n
        | pred + 1 => held
        end;
    held(0))"#,
        r#"(x: #NatType) =>
    #{node = Rec, descends = true}
    (let pair: {#NatType, #NatType} =
        #{goal = {#NatType, #NatType}}
        match x
        | 0 => (0, 1)
        | pred + 1 => pair
        end;
    (pair).0)"#,
    ] {
        let mut certifier = certifier();
        let (_, block) = opened(&mut certifier, text);
        let call = forced(&mut certifier, &block);
        assert!(group_of(&call).is_some(), "a call is kept: {call:?}");

        let kept = certifier
            .reading(|certifier| super::force_within(certifier, call.clone()))
            .expect("the call forces");
        assert_eq!(kept.identity(), call.identity(), "{kept:?}");
    }
}

/// A stuck form is the answer unwalked where its chain entered no group, and walked where it entered one the form does not name.
///
/// Mutation-checked: with the form walked whatever was entered, the first costs the looks the second does.
#[test]
fn a_stuck_form_no_call_led_to_is_not_walked() {
    const SIZE: usize = 1_000;
    let mut certifier = certifier();
    declared(&mut certifier, CALLS);
    let (_, form) = opened(
        &mut certifier,
        &fill!(
            "(tip: #NatType) => #{goal = #NatType} match tip | 0 => ${added} | pred + 1 => 0 end",
            added = added("tip", SIZE),
        ),
    );
    let (_, call) = opened(&mut certifier, "(x: #NatType) => /moving(x, 0)");
    let call = forced(&mut certifier, &call);

    let looked = |calls: Chain| {
        let before = looks();
        let kept = calls.keep(form.clone());
        let looked = looks() - before;
        assert_eq!(kept, form);

        looked
    };
    let mut entered = Chain::default();
    entered.enter(group_of(&call).expect("a call is kept"), call);
    let walked = looked(entered);
    assert!(
        walked >= SIZE as u64,
        "the form is walked, and {walked} looks are too few for it"
    );
    assert_eq!(looked(Chain::default()), 0);
}

/// Asking which of the groups a chain entered its stuck form names is one walk of that form, however many they are: what more groups add to the looks is the same over a form of any size, where a walk for each would add the form's size each time.
///
/// Mutation-checked: with the form walked once for each group, what the groups add grows with the form.
#[test]
fn a_stuck_form_is_walked_once_however_many_groups_its_chain_entered() {
    const SIZES: [usize; 2] = [1_000, 4_000];
    let looked = |count: usize, size: usize| {
        let mut certifier = certifier();
        let chain = passing(&mut certifier, count, size);

        let before = looks();
        let answer = certifier.reduce_forced(chain).expect("the chain forces");
        let looked = looks() - before;
        assert!(group_of(&answer).is_none(), "the chain ends on its answer");
        assert!(
            looked >= size as u64,
            "the form is walked, and {looked} looks are too few for it"
        );

        looked
    };

    let [small, large] = SIZES.map(|size| looked(32, size) - looked(4, size));
    let further = (SIZES[1] - SIZES[0]) as u64;
    assert!(
        large < small + further,
        "28 groups more add {small} looks over the small form and {large} over the large one, where one walk more of what the large one adds is over {further}"
    );
}
