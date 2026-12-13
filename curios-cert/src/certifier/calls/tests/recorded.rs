//! Where the recorder sees a call: in a nominal value's parameter, in every body stating it, in a carrier's or a list literal's element type, a match's stated instance and a proof argument; none an arm no reduction takes, and none a refused walk keeps.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_analysis::Segment,
    curios_common::fill,
    curios_core::{Build, Subterm, Term},
};

/// A proposition with one proof, which the fixtures below that state a proof declare.
const TRUE: &str = "induct /True: pub Prop\n| qed()\nend";

/// A call standing only in a nominal value's parameter is recorded, because the parameter is typed: `f(n)` sits in `Box(f(n)) { 3 }`, whose field is projected where it is inferred, so no conversion ever reads the value's type. Mutation-checked: counting a value's parameters without typing them leaves the group with no call, and it is accepted.
#[test]
fn a_call_in_a_nominal_values_parameter_is_recorded() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "struct /Box(A: Type): pub Type {\n    x: #NatType,\n}",
    );

    let body = "let k: #NatType = #{field = Struct(/Box, 0)} (/Box(f(n)) { 3 }).0; #NatType";

    assert!(matches!(
        infer(&mut certifier, &group(body)),
        Err(Error::StatesDescent { .. }),
    ));
}

/// A term naming a member is typed wherever it stands, whatever the certifier remembers of it. `rec a : Prop = b, b : Prop = b` states one body twice, and the call it holds is `a`'s to `b` in the first and `b`'s to itself in the second — the cycle the gate refuses. The members are propositions, so the group owes descent and its bodies read it by value, and nothing there classifies `b`: a body that is a type former over `b`, as `List(b)` is, would read `b` by value at its sort and run the budget out before the gate. Mutation-checked: with a remembered judgment answering for a term that names a member, the second body's call is never recorded, and the group is accepted.
#[test]
fn a_call_is_recorded_in_every_body_that_states_it() {
    assert!(matches!(
        infer(
            &mut certifier(),
            &term("#{descends = true} (let a: Prop = b and b: Prop = b; a)")
        ),
        Err(Error::StatesDescent { .. }),
    ));
}

/// A walk refused inside [`Certifier::tried`] leaves the recorder as it found it: the call it graded before the refusal is taken back, and the group closes on the calls of the walks that stood. The call is the control's, `f` at its caller's own argument, so the group that keeps it does not descend as it states, as the same walk in an ordinary bracket leaves it.
#[test]
fn a_refused_walk_takes_back_the_calls_it_recorded() {
    let closes = |tried: bool| {
        let mut certifier = certifier();
        let term = group("#NatType");
        let Subterm::Rec(rec) = &*term else {
            unreachable!("a group is a `rec`");
        };
        let (f, n) = (certifier.fresh(Some("f")), certifier.fresh(Some("n")));

        certifier.assume(&f, &rec.group().member_type(0));
        certifier.assume(&n, &self::term("#NatType"));
        certifier.open_group(rec.group(), &[f]);
        certifier.begin_member(0);
        certifier.bind_parameter(&n);
        let refused = |certifier: &mut Certifier| {
            certifier.record_call(&f, &[Segment::Arguments(vec![Term::free_var(&n)])])?;
            Err::<(), _>(Error::Unclassified(self::term("0")))
        };
        let outcome = match tried {
            true => certifier.tried(refused),
            false => certifier.scoped(refused),
        };
        assert!(outcome.is_err());

        certifier.close_group(rec.group())
    };

    assert!(closes(true));
    assert!(!closes(false));
}

/// An arm that is no arm of its elimination records no call: `f`'s body splits on `not(true)`, and its `true` arm adds `f` at the caller's own argument to a number applied, which no rule types. The call is typed, and graded, before its neighbour is refused; the arm is one no reduction takes, so the call is taken back with it, and the group's frame holds none. The control is the same arm under `not(false)`, where it is the arm taken and its refusal is the body's.
///
/// Mutation-checked: with what a refused walk recorded kept, the frame holds the call.
#[test]
fn an_arm_no_reduction_takes_records_no_call() {
    let checked = |argument: &str| {
        let group = term(&fill!(
            "#{node = Rec, descends = true} (let f: (n: #NatType) -> #NatType = (n: #NatType) => #{goal = #NatType} match ((c: #BoolType) => #{goal = #BoolType} match c | false => true | true => false end)(${argument}) | false => 0 | true => #NatAdd(f(n), 0(0)) end; f)",
            argument
        ));
        let Subterm::Rec(rec) = &*group else {
            unreachable!("a group is a `rec`");
        };
        let group = rec.group();
        let mut certifier = certifier();
        let f = certifier.fresh(Some("f"));
        certifier.assume(&f, &group.member_type(0));
        let local = Term::free_var(&f);
        let member = group.iter().next().expect("the group has one member");
        let (body, type_) = (member.body.open(&[&local]), member.type_.open(&[&local]));
        certifier.open_group(group, &[f]);
        certifier.begin_member(0);

        let outcome = check(&mut certifier, &body, &type_);

        (outcome.is_ok(), certifier.calls.frames[0].calls.is_empty())
    };

    assert_eq!(checked("true"), (true, true));
    assert!(!checked("false").0);
}

// A group that states nothing closes whatever its typed calls close to, and is counted among the groups that do not descend, which is how what encloses it learns of it; one that states it descends is counted nowhere. Closed with no call typed, which closes to a descent, so the statement alone is what differs.
#[test]
fn a_group_is_counted_by_what_it_states_whatever_its_typed_calls_close_to() {
    let closes = |descends: bool| {
        let mut certifier = certifier();
        let term = group("#NatType");
        let Subterm::Rec(rec) = &*term else {
            unreachable!("a group is a `rec`");
        };
        let group = rec.group().clone().stating(descends);
        let f = certifier.fresh(Some("f"));

        certifier.assume(&f, &group.member_type(0));
        certifier.open_group(&group, &[f]);
        let closed = certifier.close_group(&group);

        (closed, certifier.partial_groups())
    };

    assert_eq!(closes(true), (true, 0));
    assert_eq!(closes(false), (true, 1));
}

/// A carrier's element type is typed where the match states it, so a call standing there is recorded: `f(n)` sits in the element type of a split over `id(l)`, which no reduction reads past conversion and no variable's solution types. Mutation-checked: converting the element type without typing it leaves the group with no call, and it is accepted.
#[test]
fn a_call_in_a_carriers_element_type_is_recorded() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "let /id: (l: #ListType(#NatType)) -> #ListType(#NatType) = (l: #ListType(#NatType)) => l;",
    );

    let body = "#{goal = Type, cases = {carrier = {elem = ((x: Type) => #NatType)(f(n))}}} match /id(#List(#NatType, [])) | [] => #NatType | [h, ..t] => #NatType end";

    assert!(matches!(
        infer(&mut certifier, &group(body)),
        Err(Error::StatesDescent { .. }),
    ));
}

/// The instance a match states is typed where it is held to the scrutinee's type, so a call standing only there is recorded: `f(n)` sits in the stated instance of a split over `qed()`, which reduction reads the arm's payload off and no arm names.
#[test]
fn a_call_in_a_matchs_stated_instance_is_recorded() {
    let mut certifier = certifier();
    declared(&mut certifier, TRUE);

    let body = "#{goal = Type, cases = {family = /True, stated = ((y: Type) => #{node = InductType} /True())(f(n))}} match #{node = Variant} /True/qed() | qed() => #NatType end";

    assert!(matches!(
        infer(&mut certifier, &group(body)),
        Err(Error::StatesDescent { .. }),
    ));
}

/// An argument at a proposition is typed as every argument is, so a call standing only in a proof is recorded: `f(n)` sits in the proof `/keep` takes beside the type it answers, which erasure deletes and `/keep`'s reduct drops.
#[test]
fn a_call_in_a_proof_argument_is_recorded() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        &fill!(
            "${TRUE}\nlet /keep: (b: Type, p: #{node = InductType} /True()) -> Type = (b: Type, p: #{node = InductType} /True()) => b;",
            TRUE
        ),
    );

    let body = "/keep(#NatType, ((y: Type) => #{node = Variant} /True/qed())(f(n)))";

    assert!(matches!(
        infer(&mut certifier, &group(body)),
        Err(Error::StatesDescent { .. }),
    ));
}

/// An intrinsic's type operand is typed, so a call standing only in a list literal's element type is recorded: `f(n)` sits in the element type of the empty list a split takes apart, and no arm or goal names it.
#[test]
fn a_call_in_a_list_literals_element_type_is_recorded() {
    let body = "#{goal = Type, cases = {carrier = {elem = #NatType}}} match #List(((y: Type) => #NatType)(f(n)), []) | [] => #NatType | [h, ..t] => #NatType end";

    assert!(matches!(
        infer(&mut certifier(), &group(body)),
        Err(Error::StatesDescent { .. }),
    ));
}

/// A field that stores a member records the calls it makes whatever its typing recorded: typed under its mark, it records no call of its path, and the group, whose `order` stores `less` and whose `less` calls `order`'s other field, descends. Typed under none, it records its path as any other member named bare is, a call of each of `less`'s parts from `order`'s leading lambdas, beside the calls it makes, and the group does not. So a mark that is missed refuses more, and records nothing less.
///
/// Mutation-checked: with every typing of a member named bare taken as marked, the second group records no escape and descends.
#[test]
fn a_stored_field_records_its_calls_whatever_its_typing_recorded() {
    let closed = |marked: bool| {
        let term = term(
            "#{descends = true} (let less: {(#NatType) -> #NatType} = ((n: #NatType) => order.1(n),) and order: {{(#NatType) -> #NatType}, (#NatType) -> #NatType} = (less, (n: #NatType) => n); order)",
        );
        let Subterm::Rec(rec) = &*term else {
            panic!("two members are a group: {term:?}");
        };
        let group = rec.group();
        let mut certifier = certifier();
        let members = [
            certifier.fresh(Some("less")),
            certifier.fresh(Some("order")),
        ];
        for (index, member) in members.iter().enumerate() {
            certifier.assume(member, &group.member_type(index));
        }
        let n = certifier.fresh(Some("n"));
        certifier.assume(&n, &self::term("#NatType"));
        let [less, order] = members;
        certifier.open_group(group, &members);

        certifier.begin_member(0);
        let field = certifier.enter_field(0);
        certifier.bind_parameter(&n);
        let argument = Segment::Arguments(vec![Term::free_var(&n)]);
        certifier
            .record_call(&order, &[Segment::Field(1), argument])
            .expect("the call is graded");
        certifier.leave_field(field);

        certifier.begin_member(1);
        let place = certifier
            .calls
            .stores_member(0)
            .expect("`order` stores `less` at its first field");
        let stored = Term::free_var(&less);
        if marked {
            certifier.calls.store(&stored);
        }
        infer(&mut certifier, &stored).expect("a member is typed");
        certifier
            .record_stored(place, &stored)
            .expect("the calls are graded");

        let calls = certifier.calls.frames[0]
            .calls
            .iter()
            .map(|call| (call.caller, call.callee))
            .collect::<Vec<_>>();
        (calls, certifier.close_group(group))
    };

    let (marked, descends) = closed(true);
    let (unmarked, does_not) = closed(false);
    assert!(descends);
    assert!(!does_not);
    assert!(marked.iter().all(|call| unmarked.contains(call)));
    assert!(marked.len() < unmarked.len());
}
