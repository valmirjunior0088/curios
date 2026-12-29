//! The closed machine, checked against the strategy it accelerates.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_common::{Qualifier, fill},
    curios_core::{Global, Reducer, Subterm, UniverseContext},
};

/// `g`, which adds one, at `${universes}`, and `twice`, which applies a function twice.
const TWICE: &str = r#"
${universes}def /g: (x: #NatType) -> #NatType = (x: #NatType) => #NatAdd(x, 1);
def /twice: (f: (x: #NatType) -> #NatType) -> (x: #NatType) -> #NatType =
    (f: (x: #NatType) -> #NatType) => (x: #NatType) => f(f(x));
"#;

/// The name [`TWICE`] declares `g` under.
fn g() -> Global {
    Global::Authored(Qualifier::from(["g"]))
}

/// A global name handed to a closed function stays a name in what the machine hands back, exactly as it does under the strategy: `twice(g)` at a plain demand is `(x) => g(g(x))` with `g` *named*, not `g`'s body substituted twice. A machine that evaluates every beta argument and substitutes its value would inline a function-valued global's definition once per occurrence — and a web of definitions each naming the one before it twice would come back as a graph whose tree is `2^n`. The strategy substitutes the argument as written, so the two reducts would differ here, and this fixture is the one that sees it.
#[test]
fn the_closed_machine_keeps_a_global_argument_as_a_name() {
    let definitions = fill!(TWICE, universes = "");
    let passed = term("/twice(/g)");

    let mut machined = certifier();
    declared(&mut machined, &definitions);
    let mut strategy = strategy_certifier();
    declared(&mut strategy, &definitions);

    let reduct = machined
        .reduce(passed.clone())
        .expect("the machine reduces");
    assert_eq!(
        Some(reduct.clone()),
        strategy.reduce(passed).ok(),
        "the machine and the strategy agree on the function handed back"
    );
    assert!(
        reduct.mentions_declaration(&g()),
        "the argument survives as the name it was passed as:\n{reduct:?}"
    );
}

/// A witness named at a universe instance stays that name where it is passed as one: `twice(use g.{0})` hands back `g` at its instance, as the strategy does, where a machine that evaluated it put the witness's dictionary wherever an alias over the witness unfolded, in a reported type included. Passed as an ordinary argument the same instance is evaluated, which is what tells two instances of a family apart in a level from one: the function handed back holds `g`'s body and no name.
#[test]
fn the_closed_machine_keeps_a_witness_named_at_an_instance_as_written() {
    let definitions = fill!(
        TWICE,
        universes = "#{universe_context = {parameter_count = 1}}\n"
    );
    let passed = |mark: &str| {
        term(&fill!(
            "/twice(${mark}#{universes = {levels = [0]}} /g)",
            mark
        ))
    };

    let mut machined = certifier();
    declared(&mut machined, &definitions);
    let mut strategy = strategy_certifier();
    declared(&mut strategy, &definitions);

    let witness = machined
        .reduce(passed("use "))
        .expect("the machine reduces");
    assert_eq!(
        Some(witness.clone()),
        strategy.reduce(passed("use ")).ok(),
        "the machine and the strategy agree on the function handed back"
    );
    assert!(
        witness.mentions_declaration(&g()),
        "the witness survives as the instance it was passed as:\n{witness:?}"
    );

    let ordinary = machined.reduce(passed("")).expect("the machine reduces");
    assert!(
        !ordinary.mentions_declaration(&g()),
        "an instance passed as an ordinary argument is evaluated:\n{ordinary:?}"
    );
}

/// The bytes `data` as a literal's text, `0x[0x01, …]`.
fn bytes(data: &[u8]) -> String {
    let written: Vec<String> = data.iter().map(|byte| format!("0x{byte:02X}")).collect();

    format!("0x[{}]", written.join(", "))
}

/// The recursions the differential fixture calls: `/walk`, over a `Bytes` to its end; `/count`, whose cons arm combines the call at the tail; `/fold`, which threads an accumulator; `/countdown`, over a number; and `/past`, whose result is a function.
const RECURSIONS: &str = "
#{rec = /walk}
def /walk: (b: #BytesType) -> #NatType = (b: #BytesType) => #{goal = #NatType} match b | 0x[] => 0 | 0x[h, ..t] => /walk(t) end;
#{rec = /count}
def /count: (b: #BytesType) -> #NatType = (b: #BytesType) => #{goal = #NatType} match b | 0x[] => 0 | 0x[h, ..t] => #NatAdd(/count(t), 1) end;
#{rec = /fold}
def /fold: (acc: #NatType, b: #BytesType) -> #NatType = (acc: #NatType, b: #BytesType) => #{goal = #NatType} match b | 0x[] => acc | 0x[h, ..t] => /fold(#NatAdd(acc, #ByteToNat(h)), t) end;
#{rec = /countdown}
def /countdown: (n: #NatType) -> #NatType = (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | pred + 1 => /countdown(pred) end;
#{rec = /past}
def /past: (n: #NatType) -> (x: #NatType) -> #NatType = (n: #NatType) => #{goal = (x: #NatType) -> #NatType} match n | 0 => (x: #NatType) => x | pred + 1 => (x: #NatType) => /past(pred)(x) end;
";

/// The family the differential fixture matches over, whose entry says which payloads of a constructor are proofs.
const FAMILY: &str = "induct /E: pub Type\n| none()\n| some(a: #NatType)\nend";

/// **The differential fixture that holds the machine to the strategy.** The same closed terms are put to a certifier with the closed machine and to one without it — the recursive strategy — and the reducts must be identical, term for term, **at both demands**. The battery covers each rule the machine implements on its own: beta over eagerly-evaluated arguments, zeta's left-to-right instantiation, all four match families, projection, recursive unfolding to a value, and the two recursion shapes over a packed carrier. Both evaluators determine these completely — a first-order value at the forced demand, and at the plain one either that or the folded spelling the demand stops at — so equality here is syntactic rather than up-to-anything.
///
/// Both demands are asked because the plain one is where the machine and the strategy can disagree, on the forced-then-plain terms below: a member's call both evaluators leave folded at a plain demand is compared there but reaches nothing.
#[test]
fn the_closed_machine_agrees_with_the_strategy() {
    let non_tail = fill!("/count(${bytes})", bytes = bytes(&[7; 40]));

    let tail_fold = fill!("/fold(0, ${bytes})", bytes = bytes(&[3; 40]));

    let countdown = "/countdown(9)";

    let beta_zeta = "((x: #NatType, y: #NatType) => let y: #NatType = #NatAdd(x, 3); y)(2, 0)";

    let switch = "#{goal = #NatType} match 2 | 1 => 10 | 2 => 20 | _ => 99 end";

    let projection = "(10, 20, 30).2";

    let induct = "#{goal = #NatType, cases = {family = /E}} match #{node = Variant} /E/some(#NatAdd(40, 2)) | none() => 0 | some(a) => a end";

    // A run that forces a *bare* member and then asks a plain demand for a call on the same member. Both demands are exercised in one term, so that one run records at the first and is probed at the second: the `let` value is an intrinsic operand, which is forced, and its tail is an ordinary application, which must come back folded. Keyed on the term alone, the memo would answer what was recorded at the forced demand to the plain probe, and the machine would run the whole fold where the strategy stops at the folded spelling.
    let call = fill!("/walk(${bytes})", bytes = bytes(&[1, 2, 3]));
    let forced_then_plain = fill!("(let x: #NatType = #NatAdd(/walk, 1); ${call})", call);

    // The same order through a call and through a match rather than a bare name: the `let` value's operand is forced, so the call — or the match whose arm is the call — is remembered with the value the fold computes, and the tail asks the same term plainly, where the folded call is the answer. Keyed on the term alone, the memo would serve the forced value.
    let forced_then_plain_through = |subject: &str| {
        fill!(
            "(let x: #NatType = #NatAdd(${subject}, 1); ${subject})",
            subject
        )
    };
    let matched_call = fill!(
        "#{goal = #NatType} match true | false => 0 | true => ${call} end",
        call
    );

    // A member whose result is a function, called past its own parameters: `f(2)(3)` is the call `f(2)` applied to `3`. The plain demand stops at the folded spine, and the forced one reaches through it to the call — which a head frame evaluating its head at the plain demand would hand back unforced while the strategy unfolds it.
    let past_parameters = "/past(2)(3)";

    // The same call demanded plainly and then forced, in one run: the `let` value is instantiated at the plain demand, where the folded spine is the answer, and the tail's operand is forced. A forced probe reads the plain table as well, so the memo's guard must recognize the spine as folded and decline to record it — read one application deep, it would record the spine and serve it to the forced probe, and the sum would stick on it.
    let plain_then_forced = fill!(
        "(let value: #NatType = ${call}; #NatAdd(${call}, 0))",
        call = past_parameters
    );

    // Two closed forwardings under a hidden mark, which the machine and the strategy each contract through `eta_contracted`: one whose argument stands under its binder's mark contracts, `(@n) => ((@m) => m)(@n)` to `(@m) => m`, and one whose argument does not stays as written.
    let forwarded_under_its_mark = "(@n: #NatType) => ((@m: #NatType) => m)(@n)";
    let forwarded_across_a_mark = "(@n: #NatType) => ((x: #NatType) => x)(n)";

    for term in [
        chain(64),
        term(forwarded_under_its_mark),
        term(forwarded_across_a_mark),
        term(past_parameters),
        term(&plain_then_forced),
        term(&non_tail),
        term(&tail_fold),
        term(countdown),
        term(beta_zeta),
        term(switch),
        term(projection),
        term(induct),
        term(&forced_then_plain),
        term(&forced_then_plain_through(&call)),
        term(&forced_then_plain_through(&matched_call)),
    ] {
        let mut machined = certifier();
        let mut strategy = strategy_certifier();
        for certifier in [&mut machined, &mut strategy] {
            declared(certifier, FAMILY);
            declared(certifier, RECURSIONS);
        }

        assert_eq!(
            machined.reduce_forced(term.clone()),
            strategy.reduce_forced(term.clone()),
            "the machine and the strategy disagreed on {term:?}",
        );

        // The plain demand is a separate contract, not a weaker reading of the one above: it is where a folded recursive spelling is the answer rather than a step on the way to one, so a machine that unfolds here computes a value the strategy never offers. Asking only the forced demand would leave that whole half of the machine uncompared.
        let mut machined = certifier();
        let mut strategy = strategy_certifier();
        for certifier in [&mut machined, &mut strategy] {
            declared(certifier, FAMILY);
            declared(certifier, RECURSIONS);
        }

        assert_eq!(
            machined.reduce(term.clone()),
            strategy.reduce(term.clone()),
            "the machine and the strategy disagreed at a plain demand on {term:?}",
        );
    }
}

/// **Runs past the fusion cap are the bytes they spell under the machine as under the strategy.** A concatenation of runs too long to fuse stays a node, and both evaluators take a structural recursion through it, a byte at a time, wherever its runs meet and however they are grouped.
#[test]
fn the_closed_machine_reads_runs_past_the_fusion_cap_as_the_strategy_does() {
    let run = |byte: u8, count: usize| bytes(&vec![byte; count]);
    let spelled = fill!(
        "#BytesConcat([${a}, #BytesConcat([${b}, ${c}])])",
        a = run(0x0F, 65),
        b = run(0x55, 1),
        c = run(0xAA, 66)
    );
    let total = 65 * 0x0F + 0x55 + 66 * 0xAA;

    let holding = |mut certifier: Certifier<'static>| {
        declared(
            &mut certifier,
            "#{rec = /sum}\ndef /sum: (b: #BytesType) -> #NatType = (b: #BytesType) => #{goal = #NatType} match b | 0x[] => 0 | 0x[h, ..t] => #NatAdd(#ByteToNat(h), /sum(t)) end;",
        );

        certifier
    };
    let candidate = term(&fill!("/sum(${spelled})", spelled));
    assert_eq!(
        holding(certifier()).reduce_forced(candidate.clone()),
        Ok(term(&total.to_string())),
        "the machine reads the bytes the runs spell",
    );
    assert_eq!(
        holding(certifier()).reduce_forced(candidate.clone()),
        holding(strategy_certifier()).reduce_forced(candidate),
        "the machine and the strategy agree",
    );
}

/// A closed one-arm match on a proof of a proposition whose index pins its payload fires on the *stated* instance with the proof unevaluated — `ClosedHost::stated_payload` — and the machine and the strategy bind the same payload and reach the same value. The arm reads its payload, so the rule's second clause runs rather than the `unread` one: `match mk(5) at P(5) | mk(x) => x end` is `5` under both. A machine that read the payload off the scrutinee while the strategy read it off the stated instance (or the reverse) would answer a closed computation in a type with a value reduction of the same term would not.
#[test]
fn the_closed_machine_reads_a_stated_proof_payload_as_the_strategy_does() {
    let family = "induct /P: (i: #NatType) -> pub Prop\n| mk(x: #NatType): (x)\nend";
    let matched = term(
        "#{goal = #NatType, cases = {family = /P, stated = #{node = InductType} /P()(5)}} match #{node = Variant} /P/mk(5) | mk(x) => x end",
    );

    let mut machined = certifier();
    declared(&mut machined, family);
    let mut strategy = strategy_certifier();
    declared(&mut strategy, family);

    assert_eq!(
        machined.reduce_forced(matched.clone()),
        Ok(term("5")),
        "the stated payload is read off the pinned index",
    );
    assert_eq!(
        machined.reduce_forced(matched.clone()),
        strategy.reduce_forced(matched.clone()),
        "the machine and the strategy read one payload for {matched:?}",
    );
}

/// Declare in `certifier` the opaque `g`, a name with a type and no body: no text writes a definition without one, so the entry is declared as a judgment declares one before its body.
fn declare_g(certifier: &mut Certifier) {
    certifier
        .declare(
            &g(),
            &term("(x: #NatType) -> #NatType"),
            &UniverseContext::default(),
        )
        .expect("declared once");
}

/// `/member`, which descends from `n` to its zero case, answering `${zero}` at `${result}` there and `${step}` at each successor over `pred`.
const DESCENT: &str = "#{rec = /member}\ndef /member: (n: #NatType) -> ${result} = (n: #NatType) => #{goal = ${result}} match n | 0 => ${zero} | pred + 1 => ${step} end;";

/// `/member` ([`DESCENT`]) at `Nat`, answering `0` at zero and `step` at each successor.
fn descending(step: &str) -> String {
    fill!(DESCENT, result = "#NatType", zero = "0", step)
}

/// The differential's case of a recursive step that applies a head outside the group to the folded call: `member(3)` with `member(n) = match n | 0 => 0 | pred => g(member(pred))` and `g` opaque. The strategy's `force` keeps the folded spelling wherever the reduct still names the member, and the machine's guard reads the stuck application as neutral the same way, so both hand back `member(3)` rather than one of them `g(member(2))`. Asked apart from the loop above because `g` needs a declaration in both certifiers.
#[test]
fn the_closed_machine_folds_a_call_under_an_opaque_head_as_the_strategy_does() {
    let call = term("/member(3)");

    let mut machined = certifier();
    let mut strategy = strategy_certifier();
    for certifier in [&mut machined, &mut strategy] {
        declare_g(certifier);
        declared(certifier, &descending("/g(/member(pred))"));
    }

    assert_eq!(
        machined.reduce_forced(call.clone()),
        strategy.reduce_forced(call.clone()),
        "the machine and the strategy disagreed on {call:?}",
    );
}

/// A dispatch over a successor of an opaque call: `g(0) + 2` is no `0` and no `1` whatever `g(0)` is, so a dispatch on those keys takes its catch-all, and one that also writes `2` stays stuck, under the machine as under the strategy.
#[test]
fn the_closed_machine_takes_a_dispatch_past_its_keys_as_the_strategy_does() {
    for (keys, expected) in [
        ("| 0 => 10 | 1 => 20", Some(term("99"))),
        ("| 0 => 10 | 2 => 20", None),
    ] {
        let dispatch = term(&fill!(
            "#{goal = #NatType} match #NatAdd(/g(0), 2) ${keys} | _ => 99 end",
            keys
        ));

        let mut machined = certifier();
        declare_g(&mut machined);
        let mut strategy = strategy_certifier();
        declare_g(&mut strategy);

        let reduct = machined
            .reduce_forced(dispatch.clone())
            .expect("the machine reduces");
        assert_eq!(
            Some(reduct.clone()),
            strategy.reduce_forced(dispatch.clone()).ok(),
            "{keys}: the machine and the strategy disagreed on {dispatch:?}",
        );
        match expected {
            Some(expected) => assert_eq!(reduct, expected, "{keys}"),
            None => assert!(
                matches!(&*reduct, Subterm::Match(_)),
                "{keys}: a key the successor may be leaves the dispatch stuck: {reduct:?}"
            ),
        }
    }
}

/// The restuck call under heads the opaque one is reached through: a transparent `wrap(x) = g(x)` the machine opens to the opaque `g`, an intrinsic over the stuck call, `g(member(pred)) + 1`, and the stuck call as an argument of a second, `g(g(member(pred)))`. Each is one value however it is spelled, so the machine and the strategy hand back one forced form.
#[test]
fn the_closed_machine_folds_a_call_restuck_under_a_reached_head_as_the_strategy_does() {
    let declare = |certifier: &mut Certifier| {
        declare_g(certifier);
        declared(
            certifier,
            "def /wrap: (x: #NatType) -> #NatType = (x: #NatType) => /g(x);",
        );
    };

    for (label, step) in [
        ("wrap", "/wrap(/member(pred))"),
        ("plus one", "#NatAdd(/g(/member(pred)), 1)"),
        ("twice", "/g(/g(/member(pred)))"),
    ] {
        let call = term("/member(3)");

        let mut machined = certifier();
        let mut strategy = strategy_certifier();
        for certifier in [&mut machined, &mut strategy] {
            declare(certifier);
            declared(certifier, &descending(step));
        }

        assert_eq!(
            machined.reduce_forced(call.clone()),
            strategy.reduce_forced(call.clone()),
            "{label}: the machine and the strategy disagreed on {call:?}",
        );
    }
}

/// The call the closed machine keeps is the strategy's, the last whose group the stuck form names: `member(3)`, which descends to zero and is stuck there on the opaque `g`, is `member(0)`, where the recursion answers its own call and where it hands its match to `pick`, another group's function, and is stuck in that function's answer.
///
/// No step leaves an argument to evaluate, which the machine does before the call and the strategy after it.
#[test]
fn the_closed_machine_keeps_the_last_call_its_stuck_form_names_as_the_strategy_does() {
    let declare = |certifier: &mut Certifier| {
        declare_g(certifier);
        declared(
            certifier,
            "#{rec = /pick}\ndef /pick: (n: #NatType, value: #NatType) -> #NatType = (n: #NatType, value: #NatType) => #{goal = #NatType} match n | 0 => value | pred + 1 => /pick(pred, value) end;",
        );
    };
    let straight = "#{goal = #NatType} match n | 0 => #{goal = #NatType} match /g(0) | 0 => 0 | pred + 1 => /member(pred) end | pred + 1 => /member(pred) end";

    for (label, body) in [
        ("its own answer", straight.to_string()),
        (
            "another function's answer",
            fill!("/pick(0, ${straight})", straight),
        ),
    ] {
        let call = term("/member(3)");

        let mut machined = certifier();
        let mut strategy = strategy_certifier();
        for certifier in [&mut machined, &mut strategy] {
            declare(certifier);
            declared(
                certifier,
                &fill!(
                    "#{rec = /member}\ndef /member: (n: #NatType) -> #NatType = (n: #NatType) => ${body};",
                    body
                ),
            );
        }

        let kept = machined
            .reduce_forced(call.clone())
            .expect("the machine reduces");
        assert_eq!(kept, term("/member(0)"), "{label}");
        assert_eq!(
            Ok(kept),
            strategy.reduce_forced(call),
            "{label}: the machine and the strategy disagreed"
        );
    }
}

/// A chain that took an arm is what it computed to, a call of any declaration, in both evaluators: `member(3)`, whose step is `g(member(pred))` over an opaque `g`, is `g(member(2))`, and where the step is a definition's call that is stuck, it is that call, the first of two where one hands on to the other. A chain that ends on a `match` written in place is the call it began with, and so is one that took no arm.
#[test]
fn the_closed_machine_leaves_a_call_reached_past_an_arm_as_the_strategy_does() {
    let declare = |certifier: &mut Certifier| {
        declare_g(certifier);
        declared(
            certifier,
            "def /least: (a: #NatType, b: #NatType) -> #NatType = (a: #NatType, b: #NatType) => #{goal = #NatType} match a | 0 => 0 | pred + 1 => b end;",
        );
        declared(
            certifier,
            "def /handed: (a: #NatType, b: #NatType) -> #NatType = (a: #NatType, b: #NatType) => /least(a, b);",
        );
    };
    let armless = "#{rec = /member}\ndef /member: (n: #NatType) -> #NatType = (n: #NatType) => /least(/g(0), /member(n));";

    for (label, member, expected) in [
        (
            "an opaque call",
            descending("/g(/member(pred))"),
            "/g(/member(2))",
        ),
        (
            "a definition's call",
            descending("/least(/g(0), /member(pred))"),
            "/least(/g(0), /member(2))",
        ),
        (
            "the first of two definitions' calls",
            descending("/handed(/g(0), /member(pred))"),
            "/handed(/g(0), /member(2))",
        ),
        (
            "a match in place",
            descending("#{goal = #NatType} match /g(0) | 0 => 0 | other + 1 => /member(pred) end"),
            "/member(3)",
        ),
        ("no arm", armless.to_string(), "/member(3)"),
    ] {
        let call = term("/member(3)");

        let mut machined = certifier();
        let mut strategy = strategy_certifier();
        for certifier in [&mut machined, &mut strategy] {
            declare(certifier);
            declared(certifier, &member);
        }

        let reached = machined
            .reduce_forced(call.clone())
            .expect("the machine reduces");
        assert_eq!(reached, term(expected), "{label}");
        assert_eq!(
            Ok(reached.clone()),
            strategy.reduce_forced(call),
            "{label}: the machine and the strategy disagreed"
        );
        assert_eq!(
            machined.reduce_forced(reached.clone()),
            Ok(reached),
            "{label}: what forcing answers is its own forced form"
        );
    }
}

/// **The operands of a call that unfolds to nothing stand as the strategy leaves them.** A `foreign` has a type and no body, so a call of it is a form reduction stops on, and nothing is substituted for what it is handed: evaluated here and left as written there, one closed term would have two spellings.
#[test]
fn the_operands_of_a_call_that_unfolds_to_nothing_are_left_as_the_strategy_leaves_them() {
    let call = term("/probe(#NatAdd(1, 2))");

    let [machined, strategy] = [certifier(), strategy_certifier()].map(|mut certifier| {
        declared(&mut certifier, "foreign /probe(#NatType) -> #NatType;");

        certifier.reduce(call.clone())
    });

    assert_eq!(
        machined, strategy,
        "the machine and the strategy disagreed at a plain demand on {call:?}",
    );
}

/// A fold over the list `items`, at `result`, from the call `/member(3)` of a [`DESCENT`] that answers `result` ([`handing_down`]), by a step that hands its accumulator back.
fn folded(items: &str, result: &str) -> String {
    fill!(
        "#ListFold(#NatType, ${result}, #List(#NatType, [${items}]), /member(3), (item: #NatType, acc: ${result}) => acc)",
        items,
        result
    )
}

/// `/member` ([`DESCENT`]) at `result`, answering `zero` at zero and the call at the predecessor at each successor, so `zero` at every number, declared to `certifier`.
fn handing_down(certifier: &mut Certifier, result: &str, zero: &str) {
    declared(
        certifier,
        &fill!(DESCENT, result, zero, step = "/member(pred)"),
    );
}

/// **An operand a fold reads plainly is read plainly under the machine as under the strategy.**
///
/// A fold over the empty list is its initial value, which `reduce_intrinsic` reads at the *plain* demand (`reducer.reduce(init)`): a folded recursive call is its own normal form there, so the strategy's answer is the folded call. The machine evaluates every computed operand at [`Demand::Forced`] before the fold runs and serves those values through its `Tap`, which answers `reduce` and `reduce_forced` out of one table — so the fold reads the operand's forced value where it asked for its plain one.
///
/// The term is a closed one, so which evaluator takes it is not the caller's choice: the machine's gate decides it, and the machine's own documentation is what this holds — a closed term has one value at a demand, "evaluated by the machine inside an arm and by the recursive strategy outside it, it would reach the same value spelled two ways, and a remembered reduct, or a solution spelled from one, would follow which of the two was asked first".
#[test]
fn an_operand_a_fold_reads_plainly_is_not_served_its_forced_value() {
    let fold = term(&folded("", "#NatType"));

    let mut machined = certifier();
    let mut strategy = strategy_certifier();
    for certifier in [&mut machined, &mut strategy] {
        handing_down(certifier, "#NatType", "0");
    }

    assert_eq!(
        machined.reduce(fold.clone()),
        strategy.reduce(fold.clone()),
        "the machine and the strategy disagreed at a plain demand on {fold:?}",
    );
}

/// **A match or a projection that forces an intrinsic reads the forced form of what the fold answers.**
///
/// A fold over `[5]` whose step hands its accumulator back answers its initial value, here the folded call `member(3)`: the plain form, which a match on it or a projection out of it has to force, as the strategy forces what `whnf` answered before it dispatches. Handed the folded call, the machine's match stood stuck, and a recursion stepping through one never computed.
#[test]
fn a_match_or_a_projection_forces_what_an_intrinsic_answers() {
    let pair = "{first: #NatType, second: #NatType}";
    let matched = term(&fill!(
        "#{goal = #NatType} match ${folded} | 0 => 7 | pred + 1 => 9 end",
        folded = folded("5", "#NatType")
    ));
    let projected = term(&fill!("${folded}.0", folded = folded("5", pair)));

    for (label, candidate, result, zero) in [
        ("the match", &matched, "#NatType", "0"),
        ("the projection", &projected, pair, "(0, 1)"),
    ] {
        let mut machined = certifier();
        let mut strategy = strategy_certifier();
        for certifier in [&mut machined, &mut strategy] {
            handing_down(certifier, result, zero);
        }
        assert_eq!(
            machined.reduce(candidate.clone()),
            strategy.reduce(candidate.clone()),
            "{label}: the machine and the strategy disagreed at a plain demand on {candidate:?}",
        );
        assert_eq!(
            machined.reduce_forced(candidate.clone()),
            strategy.reduce_forced(candidate.clone()),
            "{label}: the machine and the strategy disagreed at the forced demand on {candidate:?}",
        );
    }
    let mut machined = certifier();
    handing_down(&mut machined, "#NatType", "0");
    assert_eq!(
        machined.reduce(matched),
        Ok(term("7")),
        "the match took no arm"
    );
}

/// A dispatch on an integer's keys: a literal takes its key's arm, one no key names the catch-all, and an integer that is no literal, `NatToInt` of an opaque call, stays stuck, under the machine as under the strategy.
#[test]
fn the_closed_machine_takes_an_integers_dispatch_as_the_strategy_does() {
    for (scrutinee, expected) in [
        ("-1", Some(term("10"))),
        ("+2", Some(term("20"))),
        ("+7", Some(term("99"))),
        ("#NatToInt(/g(0))", None),
    ] {
        let dispatch = term(&fill!(
            "#{goal = #NatType} match ${scrutinee} | -1 => 10 | +2 => 20 | _ => 99 end",
            scrutinee
        ));

        let mut machined = certifier();
        declare_g(&mut machined);
        let mut strategy = strategy_certifier();
        declare_g(&mut strategy);

        let reduct = machined
            .reduce_forced(dispatch.clone())
            .expect("the machine reduces");
        assert_eq!(
            Some(reduct.clone()),
            strategy.reduce_forced(dispatch.clone()).ok(),
            "{scrutinee}: the machine and the strategy disagreed on {dispatch:?}",
        );
        match expected {
            Some(expected) => assert_eq!(reduct, expected, "{scrutinee}"),
            None => assert!(
                matches!(&*reduct, Subterm::Match(_)),
                "{scrutinee}: an integer that is no literal leaves the dispatch stuck: {reduct:?}"
            ),
        }
    }
}

/// A dispatch on a byte's keys: a literal takes its key's arm, and one no key names the catch-all, under the machine as under the strategy.
#[test]
fn the_closed_machine_takes_a_bytes_dispatch_as_the_strategy_does() {
    for (scrutinee, expected) in [
        ("#Byte(65)", Some(term("10"))),
        ("#Byte(66)", Some(term("20"))),
        ("#Byte(7)", Some(term("99"))),
    ] {
        let dispatch = term(&fill!(
            "#{goal = #NatType} match ${scrutinee} | #Byte(65) => 10 | #Byte(66) => 20 | _ => 99 end",
            scrutinee
        ));

        let mut machined = certifier();
        declare_g(&mut machined);
        let mut strategy = strategy_certifier();
        declare_g(&mut strategy);

        let reduct = machined
            .reduce_forced(dispatch.clone())
            .expect("the machine reduces");
        assert_eq!(
            Some(reduct.clone()),
            strategy.reduce_forced(dispatch.clone()).ok(),
            "{scrutinee}: the machine and the strategy disagreed on {dispatch:?}",
        );
        assert_eq!(Some(reduct), expected, "{scrutinee}");
    }
}

/// `F`, a family of data whose one case stands at `0`, and `Q`, a proposition whose one case stands at `0` and holds no payload.
const ONE_CASE: &str = "induct /F: (i: #NatType) -> pub Type\n| c(): (0)\nend\ninduct /Q: (i: #NatType) -> pub Prop\n| q(): (0)\nend";

/// Declare in `certifier` the families of [`ONE_CASE`], and `loop`, a name at `F(1)`, and `held`, a name at `Q(0)`, each with a type and no body, as a definition whose recursion does not descend is declared, and a proof.
fn declare_opaque_cases(certifier: &mut Certifier) {
    declared(certifier, ONE_CASE);
    for (name, type_) in [
        ("loop", "#{node = InductType} /F()(1)"),
        ("held", "#{node = InductType} /Q()(0)"),
    ] {
        certifier
            .declare(
                &Global::Authored(Qualifier::from([name])),
                &term(type_),
                &UniverseContext::default(),
            )
            .expect("declared once");
    }
}

/// A closed one-arm match reads nothing of its scrutinee only where it states the proposition it eliminates, under the machine as under the strategy: `match held | q() => 7 end`, stating `Q(0)`, is `7` with `held` unread, while `match loop | c() => 7 end` on data is taken by its scrutinee's value and stands where `loop` unfolds to nothing, its arm being one the indices rule out and no judgment typed.
#[test]
fn a_closed_match_reads_nothing_of_its_scrutinee_only_where_it_states_a_proposition() {
    let on_data = term("#{goal = #NatType, cases = {family = /F}} match /loop | c() => 7 end");
    let on_a_proof = term(
        "#{goal = #NatType, cases = {family = /Q, stated = #{node = InductType} /Q()(0)}} match /held | q() => 7 end",
    );

    for mut certifier in [certifier(), strategy_certifier()] {
        declare_opaque_cases(&mut certifier);
        assert_eq!(certifier.reduce_forced(on_a_proof.clone()), Ok(term("7")));
        let reduct = certifier.reduce_forced(on_data.clone()).expect("reduces");
        assert!(
            matches!(&*reduct, Subterm::Match(_)),
            "a match on data over `loop` stood: {reduct:?}"
        );
    }
}
