//! An arm's case equation on a term that names a loop, a recursion not shown to end: an arm knows its case of one as it knows it of a local, and nothing outside the arm does.

use {super::test_support::*, crate::*, curios_common::fill};

/// `/g`, not shown to end, with what reaches it: `/found` by its name, `/pick(/g(1))` as a value of a family, `/drop(x, /g(1))` beside a local its reduct does not name, and `/T` a type chosen by a `Bool`.
const LOOP: &str = r#"
#{rec = /g, inhabitant = () => (n: #NatType) => 0}
def /g: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | k + 1 => /g(#NatAdd(k, 1)) end;
def /found: #NatType = /g(1);
def /drop: (n: #NatType, m: #NatType) -> #NatType = (n: #NatType, m: #NatType) => m;
def /T: (b: #BoolType) -> Type =
    (b: #BoolType) => #{goal = Type} match b | false => #BoolType | true => #NatType end;
induct /Maybe: pub Type
| none()
| some(x: #NatType)
end
def /pick: (n: #NatType) -> #{node = InductType} /Maybe() =
    (n: #NatType) =>
        #{goal = #{node = InductType} /Maybe()} match n
        | 0 => /Maybe/none()
        | k + 1 => /Maybe/some(k)
        end;
def /present: (m: #{node = InductType} /Maybe()) -> #BoolType =
    (m: #{node = InductType} /Maybe()) =>
        #{goal = #BoolType, cases = {family = /Maybe}} match m | none() => false | some(_) => true end;
"#;

/// The same over a `/g` that ends, which computes.
const ENDS: &str = r#"
def /g: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | k + 1 => k end;
def /found: #NatType = /g(1);
"#;

/// `/g(1) <= 2` and the same of `/found`, which is it.
const CALLED: &str = "#NatLe(/g(1), 2)";
const NAMED: &str = "#NatLe(/found, 2)";

/// A number, where `claim` computes to `true` as it stands.
fn holds(claim: &str) -> String {
    fill!(
        "((h: /sys/Bool/Holds(${claim})) => 1)(/sys/Bool/True/qed())",
        claim
    )
}

/// `claim` the other way about.
fn not(claim: &str) -> String {
    fill!(
        "#{goal = #BoolType} match ${claim} | false => true | true => false end",
        claim
    )
}

/// A number by the case of `guard`.
fn split(guard: &str, yes: &str, no: &str) -> String {
    fill!(
        "(#{goal = #NatType} match ${guard} | false => ${no} | true => ${yes} end)",
        guard,
        yes,
        no
    )
}

/// The number `value` beside a proof that `claim` holds, made after it.
fn beside(value: &str, claim: &str) -> String {
    fill!(
        "{n: #NatType, h: /sys/Bool/Holds(${claim})} = (${value}, /sys/Bool/True/qed());",
        value,
        claim
    )
}

/// What the certifier says of `/p`, declared as `stated` over `declared`.
fn judged(declared: &str, stated: &str) -> Vec<Refusal> {
    text_refusals(&fill!(
        "${PROPOSITIONS}\n${declared}\ndef /p: ${stated}",
        PROPOSITIONS,
        declared,
        stated
    ))
}

/// That `/p` is accepted at each of `accepted` and refused, as a mismatch, at each of `refused`, over [`LOOP`].
#[track_caller]
fn told_apart(accepted: &[String], refused: &[String]) {
    for stated in accepted {
        assert_eq!(judged(LOOP, stated), Vec::new(), "{stated}");
    }
    for stated in refused {
        let verdicts = judged(LOOP, stated);
        assert!(
            matches!(
                &verdicts[..],
                [Refusal { name: Some(p), error: Error::Mismatch { .. } }] if *p == global("p")
            ),
            "{stated}: {verdicts:?}"
        );
    }
}

/// `/p` as a number.
fn number(value: &str) -> String {
    fill!("#NatType = ${value};", value)
}

// The claim is the guard's own, in the arm that says it: `true` in one, `false` in the other, and through an arm on the same guard inside.
#[test]
fn an_arm_knows_its_case_of_a_loop() {
    let (yes, no) = (holds(CALLED), holds(&not(CALLED)));
    let inner = [split(CALLED, &yes, "0"), split(CALLED, "0", &no)];

    told_apart(
        &[
            number(&split(CALLED, &yes, "0")),
            number(&split(CALLED, "0", &no)),
            number(&split(CALLED, &yes, &no)),
            number(&split(CALLED, &inner[0], &inner[1])),
        ],
        &[
            number(&split(CALLED, "0", &yes)),
            number(&split(CALLED, &no, "0")),
        ],
    );
}

// The same claims computed, so each is accepted wherever it is true.
#[test]
fn an_arm_over_a_recursion_that_ends_asks_nothing_of_its_case() {
    let yes = holds(CALLED);

    for stated in [
        number(&split(CALLED, &yes, "0")),
        beside(&split(CALLED, &yes, "0"), CALLED),
    ] {
        assert_eq!(judged(ENDS, &stated), Vec::new(), "{stated}");
    }
}

// What the arm reads is remembered for as long as the arm: asked again after it, before it, beside it in the other arm, and in a sum whose second operand is the other arm, it is unknown.
#[test]
fn what_an_arm_knows_of_a_loop_is_known_nowhere_else() {
    let (yes, no) = (holds(CALLED), holds(&not(CALLED)));
    let sum = |left: &str, right: &str| fill!("#NatAdd(${left}, ${right})", left, right);

    told_apart(
        &[number(&sum(
            &split(CALLED, &yes, "0"),
            &split(CALLED, &yes, "0"),
        ))],
        &[
            beside(&split(CALLED, &yes, "0"), CALLED),
            beside(&split(CALLED, "0", &no), &not(CALLED)),
            fill!(
                "{h: /sys/Bool/Holds(${claim}), n: #NatType} = (/sys/Bool/True/qed(), ${value});",
                claim = CALLED,
                value = &split(CALLED, &yes, "0")
            ),
            number(&sum(&split(CALLED, &yes, "0"), &split(CALLED, "0", &yes))),
        ],
    );
}

// A definition that comes to the loop is one with it, in either order, and another call of the loop is not.
#[test]
fn an_arm_knows_a_loop_by_its_name_and_by_its_call() {
    told_apart(
        &[
            number(&split(NAMED, &holds(CALLED), "0")),
            number(&split(CALLED, &holds(NAMED), "0")),
        ],
        &[
            beside(&split(NAMED, &holds(CALLED), "0"), CALLED),
            number(&split(CALLED, &holds("#NatLe(/g(2), 2)"), "0")),
        ],
    );
}

// The number is one past what its arm binds, a value of the family is the constructor its arm is at, and a type chosen by the guard is the one the arm's case chooses.
#[test]
fn an_arm_knows_a_number_a_value_and_a_type_that_come_of_a_loop() {
    let counted = |zero: &str, more: &str| {
        fill!(
            "(#{goal = #NatType} match /g(1) | 0 => ${zero} | k + 1 => ${more} end)",
            zero,
            more
        )
    };
    let picked = |none: &str, some: &str| {
        fill!(
            "(#{goal = #NatType, cases = {family = /Maybe}} match /pick(/g(1)) | none() => ${none} | some(_) => ${some} end)",
            none,
            some
        )
    };
    let typed = |value: &str| fill!("((z: /T(${CALLED})) => 1)(${value})", CALLED, value);
    let positive = holds("#NatLe(1, /g(1))");
    let present = holds("/present(/pick(/g(1)))");

    told_apart(
        &[
            number(&counted("0", &positive)),
            number(&picked("0", &present)),
            number(&split(CALLED, &typed("5"), &typed("true"))),
        ],
        &[
            number(&counted(&positive, "0")),
            beside(&counted("0", &positive), "#NatLe(1, /g(1))"),
            number(&picked(&present, "0")),
            beside(&picked("0", &present), "/present(/pick(/g(1)))"),
            number(&split(CALLED, &typed("5"), &typed("5"))),
            fill!(
                "{n: #NatType, m: #NatType} = (${inside}, ${after});",
                inside = &split(CALLED, &typed("5"), "0"),
                after = &typed("5")
            ),
        ],
    );
}

// The second guard's binder is a part of the first's subject, which no name of the first's tells: `/found` is a definition closed over the loop.
#[test]
fn two_guards_on_one_loop_meet() {
    let counted = |guard: &str, more: &str| {
        let inner = fill!(
            "(#{goal = #NatType} match /g(1) | 0 => 0 | k + 1 => ${more} end)",
            more
        );

        number(&split(guard, &inner, "0"))
    };
    let below = |most: &str| holds(&fill!("#NatLe(#NatAdd(k, 1), ${most})", most));

    told_apart(
        &[counted(CALLED, &below("2")), counted(NAMED, &below("2"))],
        &[counted(CALLED, &below("1")), counted(NAMED, &below("1"))],
    );
}

// `/drop(x, /g(1)) <= 2` names `x`, and the `3` arm of `match x` restates it as `/drop(3, /g(1)) <= 2`, which names the loop alone.
#[test]
fn an_arms_restatement_that_names_a_loop_alone_is_recorded_for_that_arm() {
    let inner = fill!(
        "(#{goal = #NatType} match x | 3 => ${claim} | _ => 0 end)",
        claim = &holds(CALLED)
    );
    let function = fill!(
        "(x: #NatType) => ${body}",
        body = &split("#NatLe(/drop(x, /g(1)), 2)", &inner, "0")
    );

    told_apart(
        &[fill!("(x: #NatType) -> #NatType = ${function};", function)],
        &[fill!(
            "{f: (x: #NatType) -> #NatType, h: /sys/Bool/Holds(${claim})} = (${function}, /sys/Bool/True/qed());",
            claim = CALLED,
            function
        )],
    );
}

// Two cases of one loop hold together nowhere, so what follows from both is absurd: provable under both, and closed nowhere.
#[test]
fn two_cases_of_a_loop_at_once_prove_nothing_outside_the_arms_that_say_them() {
    let absurd = fill!(
        r#"
        def /both: (n: #NatType, h: /sys/Bool/Holds(#NatLe(n, 2)), k: /sys/Bool/Holds(${not})) -> /sys/Bool/False =
            (n: #NatType, h: /sys/Bool/Holds(#NatLe(n, 2)), k: /sys/Bool/Holds(${not})) =>
                #{goal = /sys/Bool/False} match #NatLe(n, 2) | false => h | true => k end;
        "#,
        not = &not("#NatLe(n, 2)")
    );
    let declared = fill!("${LOOP}${absurd}", LOOP, absurd);
    let both = "/both(/g(1), /sys/Bool/True/qed(), /sys/Bool/True/qed())";
    let dead = fill!("((f: /sys/Bool/False) => 1)(${both})", both);
    let within = number(&split(CALLED, &split(CALLED, "0", &dead), "0"));
    assert_eq!(judged(&declared, &within), Vec::new());

    for stated in [
        fill!(
            "{n: #NatType, f: /sys/Bool/False} = (${inside}, ${both});",
            inside = &split(CALLED, &split(CALLED, "0", &dead), "0"),
            both
        ),
        fill!("/sys/Bool/False = ${both};", both),
        fill!(
            "/sys/Bool/False = #{goal = /sys/Bool/False} match ${CALLED} | false => ${both} | true => ${both} end;",
            CALLED,
            both
        ),
    ] {
        let verdicts = judged(&declared, &stated);
        assert!(
            refuses(&verdicts, Some("p"), |error| matches!(
                error,
                Error::Mismatch { .. }
            )),
            "{stated}: {verdicts:?}"
        );
    }
}

// Where `/g(1)` is `0`, `/chosen` at any level answers `Nat`, so two of its instances are one type and a value passes from one to the other. Elsewhere it may answer `Type u`, and the two are apart: the levels a climb of it holds are read under the arm's equation, and are the arm's. Its own type names no level, which would tell the two apart in the arm too.
#[test]
fn what_a_recursion_holds_in_an_arm_on_a_loop_is_not_what_it_holds_after_it() {
    let chosen = r#"
        #{rec = /chosen, universe_context = {parameter_count = 1, constraints = [u <= 1]}}
        def /chosen: (n: #NatType) -> #{level = 2} Type =
            (n: #NatType) =>
                #{goal = #{level = 2} Type} match n
                | 0 =>
                    #{goal = #{level = 2} Type} match /g(1) | 0 => #NatType | j + 1 => #{level = u} Type end
                | k + 1 => (#{universes = {levels = [u]}} /chosen)(k)
                end;
    "#;
    let declared = fill!("${LOOP}${chosen}", LOOP, chosen);
    let passed = "(((z: (#{universes = {levels = [1]}} /chosen)(x)) => 0)(v))";
    let function = "(x: #NatType, v: (#{universes = {levels = [0]}} /chosen)(x))";
    let inside = fill!(
        "(#{goal = #NatType} match /g(1) | 0 => ${passed} | j + 1 => 0 end)",
        passed
    );
    let stated = |body: &str| {
        fill!(
            "${function} -> #NatType = ${function} => ${body};",
            function,
            body
        )
    };

    assert_eq!(judged(&declared, &stated(&inside)), Vec::new());
    for body in [
        passed.to_owned(),
        fill!("#NatAdd(${inside}, ${passed})", inside, passed),
    ] {
        let verdicts = judged(&declared, &stated(&body));
        assert!(
            refuses(&verdicts, Some("p"), |error| matches!(
                error,
                Error::Mismatch { .. }
            )),
            "{body}: {verdicts:?}"
        );
    }
}

// `/shown` proves `/Is()(/g(1))`, whose one constructor is pinned by its index, so a match on it binds `x` to `/g(1)` with the proof unread. The match states the instance it reads that off, so `/chosen` names the loop by what it states, and what a climb of it holds is the arm's.
#[test]
fn what_a_recursion_reads_of_a_loop_off_a_stated_instance_is_the_arms() {
    let chosen = r#"
        induct /Is: (i: #NatType) -> pub Prop
        | mk(x: #NatType): (x)
        end
        #{proof = true}
        def /shown: #{node = InductType} /Is()(/g(1)) = #{node = Variant} /Is/mk(/g(1));
        #{rec = /chosen, universe_context = {parameter_count = 1, constraints = [u <= 1]}}
        def /chosen: (n: #NatType) -> #{level = 2} Type =
            (n: #NatType) =>
                #{goal = #{level = 2} Type} match n
                | 0 =>
                    #{goal = #{level = 2} Type, cases = {family = /Is, stated = #{node = InductType} /Is()(/g(1))}} match /shown
                    | mk(x) => #{goal = #{level = 2} Type} match x | 0 => #NatType | j + 1 => #{level = u} Type end
                    end
                | k + 1 => (#{universes = {levels = [u]}} /chosen)(k)
                end;
    "#;
    let declared = fill!("${LOOP}${chosen}", LOOP, chosen);
    let passed = "(((z: (#{universes = {levels = [1]}} /chosen)(x)) => 0)(v))";
    let function = "(x: #NatType, v: (#{universes = {levels = [0]}} /chosen)(x))";
    let inside = fill!(
        "(#{goal = #NatType} match /g(1) | 0 => ${passed} | j + 1 => 0 end)",
        passed
    );
    let stated = |body: &str| {
        fill!(
            "${function} -> #NatType = ${function} => ${body};",
            function,
            body
        )
    };

    for body in [
        passed.to_owned(),
        fill!("#NatAdd(${inside}, ${passed})", inside, passed),
    ] {
        let verdicts = judged(&declared, &stated(&body));
        assert!(
            refuses(&verdicts, Some("p"), |error| matches!(
                error,
                Error::Mismatch { .. }
            )),
            "{body}: {verdicts:?}"
        );
    }
    assert_eq!(judged(&declared, &stated(&inside)), Vec::new());
}

// The same payload as a number: `/read` is `/g(1)`, and an arm on the call knows its case of `/read`.
#[test]
fn an_arm_knows_a_loop_a_match_on_a_proof_reads_off_its_instance() {
    let shown = r#"
        induct /Is: (i: #NatType) -> pub Prop
        | mk(x: #NatType): (x)
        end
        #{proof = true}
        def /shown: #{node = InductType} /Is()(/g(1)) = #{node = Variant} /Is/mk(/g(1));
        def /read: #NatType = #{goal = #NatType, cases = {family = /Is, stated = #{node = InductType} /Is()(/g(1))}} match /shown | mk(x) => x end;
    "#;
    let declared = fill!("${LOOP}${shown}", LOOP, shown);
    let claim = "#NatLe(/read, 2)";
    let inside = split(CALLED, &holds(claim), "0");

    assert_eq!(judged(&declared, &number(&inside)), Vec::new());
    assert!(!judged(&declared, &beside(&inside, claim)).is_empty());
}

// `/At` has one constructor, built at `/found`, so the loop stands behind a family's name: that it is built at `0` is so in the arm where `/found` is `0`, and neither in the other arm nor beside the match. Beside it, that it is built at `/found` is.
#[test]
fn an_arm_knows_a_loop_a_constructors_index_names() {
    let declared = fill!(
        "${LOOP}\ninduct /At: (n: #NatType) -> pub Prop\n| at(): (/found)\nend",
        LOOP
    );
    let instance = |index: &str| fill!("#{node = InductType} /At()(${index})", index);
    let built = "#{node = Variant} /At/at()";
    let claim = fill!(
        "((h: ${instance}) => 1)(${built})",
        instance = &instance("0"),
        built
    );
    let arms = |zero: &str, more: &str| {
        fill!(
            "(#{goal = #NatType} match /found | 0 => ${zero} | k + 1 => ${more} end)",
            zero,
            more
        )
    };
    let inside = arms(&claim, "0");
    let after = |index: &str| {
        fill!(
            "{n: #NatType, h: ${instance}} = (${inside}, ${built});",
            instance = &instance(index),
            inside,
            built
        )
    };

    for stated in [number(&inside), after("/found")] {
        assert_eq!(judged(&declared, &stated), Vec::new(), "{stated}");
    }
    for stated in [number(&arms("0", &claim)), after("0")] {
        let verdicts = judged(&declared, &stated);
        assert!(
            refuses(&verdicts, Some("p"), |error| matches!(
                error,
                Error::Mismatch { .. }
            )),
            "{stated}: {verdicts:?}"
        );
    }
}

/// `/a` and `/b`, one group not shown to end: `/b` splits on `/a(0) <= 2`, a call of a member under way, and answers `${yes}` where it holds and `${no}` where it does not.
const GROUP: &str = r#"
#{rec = /a, inhabitant = () => (n: #NatType) => 0}
def /a: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | k + 1 => /b(#NatAdd(k, 1)) end;
#{rec = /a, inhabitant = () => (n: #NatType) => 0}
def /b: (n: #NatType) -> #NatType =
    (n: #NatType) =>
        #{goal = #NatType} match n
        | 0 => 0
        | k + 1 =>
            (#{goal = #NatType} match #NatLe(/a(0), 2) | false => ${no} | true => ${yes} end)
        end;
"#;

// Inside its group a member is under way: an arm knows its case of a call of one, the other arm does not, and an arm on a loop of another declaration around it moves neither. A group is refused under its first member's name.
#[test]
fn an_arm_inside_a_group_knows_its_case_of_a_member_under_way() {
    let claim = holds("#NatLe(/a(0), 2)");
    let within_another = split(NAMED, &claim, "0");
    let group = |yes: &str, no: &str| {
        text_refusals(&fill!(
            "${PROPOSITIONS}\n${LOOP}\n${group}",
            PROPOSITIONS,
            LOOP,
            group = &fill!(GROUP, yes, no)
        ))
    };

    for claimed in [claim, within_another] {
        assert_eq!(group(&claimed, "0"), Vec::new(), "{claimed}");

        let verdicts = group("0", &claimed);
        assert!(
            refuses(&verdicts, Some("a"), |error| matches!(
                error,
                Error::Mismatch { .. }
            )),
            "{claimed}: {verdicts:?}"
        );
    }
}
