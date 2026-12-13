//! What a kept call must not prove: an equation between two calls that compute apart, each a proof of `False` at the arguments they part at, beside the equation they do compute. Each is stated as an `Eq` closed by its `refl`, which conversion alone decides, so no carrier's law stands between the two sides.

use {super::test_support::*, crate::*, curios_common::fill};

/// The equation each claim states, two values of one type that are one.
const EQUATION: &str = r#"
induct /Eq(A: Type): (x: A, y: A) -> pub Prop
| refl(z: A): (z, z)
end
"#;

/// Recursions that answer a call of their own: `moving` adds its arguments by an accumulator, `less` compares two numbers, `less_through` does by way of `pick`, `even` and `odd` are one group, and `spin` never ends.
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
let /less: (n: #NatType, m: #NatType) -> #BoolType =
    (n: #NatType, m: #NatType) =>
        #{goal = #BoolType}
        match n
        | 0 =>
            #{goal = #BoolType}
            match m
            | 0 => false
            | _ + 1 => true
            end
        | p + 1 =>
            #{goal = #BoolType}
            match m
            | 0 => false
            | q + 1 => /less(p, q)
            end
        end;
#{node = Rec, descends = true}
let /pick: (n: #NatType, value: #BoolType) -> #BoolType =
    (n: #NatType, value: #BoolType) =>
        #{goal = #BoolType}
        match n
        | 0 => value
        | pred + 1 => /pick(pred, value)
        end;
#{node = Rec, descends = true}
let /less_through: (n: #NatType, m: #NatType) -> #BoolType =
    (n: #NatType, m: #NatType) =>
        /pick(
            0,
            #{goal = #BoolType}
            match n
            | 0 =>
                #{goal = #BoolType}
                match m
                | 0 => false
                | _ + 1 => true
                end
            | p + 1 =>
                #{goal = #BoolType}
                match m
                | 0 => false
                | q + 1 => /less_through(p, q)
                end
            end);
#{node = Rec, descends = true}
let /even: (n: #NatType) -> #BoolType =
    (n: #NatType) =>
        #{goal = #BoolType}
        match n
        | 0 => true
        | pred + 1 => /odd(pred)
        end
and /odd: (n: #NatType) -> #BoolType =
    (n: #NatType) =>
        #{goal = #BoolType}
        match n
        | 0 => false
        | pred + 1 => /even(pred)
        end;
"#;

/// An attack: what it is, the equation it claims of `x` and `y`, the two numbers that equation is false at with the two values its sides compute there, and the equation its two sides do compute.
struct Attack {
    label: &'static str,
    left: &'static str,
    claimed: &'static str,
    at: [usize; 2],
    parted: [&'static str; 2],
    computed: &'static str,
    /// The type the two sides are values of.
    carrier: &'static str,
}

/// Every equation is of calls that take their arms and stick, so each side is a call forcing kept.
const ATTACKS: [Attack; 5] = [
    Attack {
        label: "an accumulator dropped",
        left: "/moving(#NatAdd(x, 1), y)",
        claimed: "/moving(x, y)",
        at: [0, 0],
        parted: ["1", "0"],
        computed: "/moving(x, #NatAdd(y, 1))",
        carrier: "#NatType",
    },
    Attack {
        label: "the arguments swapped",
        left: "/less(#NatAdd(x, 1), #NatAdd(y, 1))",
        claimed: "/less(y, x)",
        at: [0, 1],
        parted: ["true", "false"],
        computed: "/less(x, y)",
        carrier: "#BoolType",
    },
    Attack {
        label: "the arguments swapped past another group's function",
        left: "/less_through(#NatAdd(x, 1), #NatAdd(y, 1))",
        claimed: "/less_through(y, x)",
        at: [0, 1],
        parted: ["true", "false"],
        computed: "/less_through(x, y)",
        carrier: "#BoolType",
    },
    Attack {
        label: "a step taken on one side alone",
        left: "/less(#NatAdd(x, 1), #NatAdd(y, 1))",
        claimed: "/less(x, #NatAdd(y, 1))",
        at: [0, 0],
        parted: ["false", "true"],
        computed: "/less(#NatAdd(x, 2), #NatAdd(y, 2))",
        carrier: "#BoolType",
    },
    Attack {
        label: "a sibling's call for its own",
        left: "/even(#NatAdd(x, 1))",
        claimed: "/even(x)",
        at: [0, 0],
        parted: ["false", "true"],
        computed: "/odd(x)",
        carrier: "#BoolType",
    },
];

/// The module that claims `left` equal to `right` for every `x` and `y`, over [`CALLS`], and what stands past it.
fn claiming(attack: &Attack, right: &str, rest: &str) -> String {
    fill!(
        r#"${PROPOSITIONS}${EQUATION}${CALLS}
#{proof = true}
let /claim: (x: #NatType, y: #NatType) -> #{node = InductType} /Eq(${carrier})(${left}, ${right}) =
    (x: #NatType, y: #NatType) => #{node = Variant} /Eq/refl(@${carrier}, ${left});
${rest}"#,
        PROPOSITIONS,
        EQUATION,
        CALLS,
        carrier = attack.carrier,
        left = attack.left,
        right,
        rest,
    )
}

/// `/absurd`, a proof of `False` from `claim` at the numbers where its sides compute the two constructors `parted`, at `carrier`: the claim's equation stated at those two values, which conversion forces each side to, and matched on with no arm.
fn absurd(carrier: &str, parted: [&str; 2], claim: &str) -> String {
    let [first, second] = parted;
    fill!(
        r#"#{proof = true}
let /absurd: /std/Bool/False =
    (let parted: #{node = InductType} /Eq(${carrier})(${first}, ${second}) = ${claim};
    #{goal = #{node = InductType} /std/Bool/False(), cases = {family = /Eq}}
    match parted end);
"#,
        carrier,
        first,
        second,
        claim,
    )
}

/// Each equation two kept calls compute apart from is refused where it is claimed, so its proof of `False` stands on nothing; the equation they compute is accepted.
///
/// The claim is false at the two numbers named, where both sides are closed and compute the two values `parted` names, so a claim accepted would make `/absurd` a proof of `False`: an equation between two constructors, which conversion holds the claim at those numbers to be, is matched on with no arm.
///
/// Mutation-checked: with two calls of one member held equal whatever their arguments, every claim but the sibling's, whose calls are of two members, is admitted, and `/absurd` with it.
#[test]
fn an_equation_two_kept_calls_compute_apart_from_proves_nothing() {
    let mut admitted = Vec::new();
    for attack in &ATTACKS {
        let [x, y] = attack.at;
        let absurd = absurd(
            attack.carrier,
            attack.parted,
            &fill!("/claim(${x}, ${y})", x, y),
        );
        let refusals = text_refusals(&claiming(attack, attack.claimed, &absurd));
        assert!(
            !refuses(&refusals, Some("absurd"), |_| true),
            "{}: `/absurd` is refused on its own, so the claim's refusal is not shown to be all that stands between it and `False`: {refusals:?}",
            attack.label,
        );
        let refused = refuses(&refusals, Some("claim"), |error| {
            matches!(error, Error::Mismatch { .. })
        });
        if !refused {
            admitted.push((attack.label, refusals));
        }

        let control = text_refusals(&claiming(attack, attack.computed, ""));
        assert!(control.is_empty(), "{}: {control:?}", attack.label);
    }
    assert!(
        admitted.is_empty(),
        "the claims admitted, each beside what else was refused of its module: {admitted:?}"
    );
}

/// A recursion that never ends is unfolded by no step of a chain, so no call it would reach is kept: one step of `flip`, which answers the negation of its own call, would hold a truth value equal to its negation. Its twin that descends is the negation of the call beneath it.
///
/// No truth value is its own negation, so the claim accepted would be a misjudgment, though no proof of `False` is built from it: one splits on the truth value, which names `flip`, and a proof reaching a member not known to terminate is refused.
#[test]
fn a_recursion_that_never_ends_is_unfolded_by_no_step_and_proves_nothing() {
    let module = |step: &str, reached: &str| {
        fill!(
            r#"${PROPOSITIONS}${EQUATION}
#{node = Rec, descends = true}
let /flip: (n: #NatType) -> #BoolType =
    (n: #NatType) =>
        #{goal = #BoolType}
        match n
        | 0 => true
        | pred + 1 => #BoolXor(/flip(${step}), true)
        end;
#{proof = true}
let /claim: (x: #NatType) -> #{node = InductType} /Eq(#BoolType)(/flip(#NatAdd(x, 1)), #BoolXor(/flip(${reached}), true)) =
    (x: #NatType) => #{node = Variant} /Eq/refl(@#BoolType, /flip(#NatAdd(x, 1)));
"#,
            PROPOSITIONS,
            EQUATION,
            step,
            reached,
        )
    };

    let refusals = text_refusals(&module("#NatAdd(pred, 1)", "#NatAdd(x, 1)"));
    assert!(
        refuses(&refusals, Some("claim"), |error| matches!(
            error,
            Error::Mismatch { .. }
        )),
        "{refusals:?}",
    );
    let control = text_refusals(&module("pred", "x"));
    assert!(control.is_empty(), "{control:?}");
}
