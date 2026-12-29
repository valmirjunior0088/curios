//! What an arm puts in force and where it ends: what its case teaches, the locals its solution re-types, and the spellings settled under them, asked of a term inside a lambda, under a nested arm, beside a `let`, in the arm's sibling and after the arm.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_common::fill,
    curios_core::Term,
};

/// `match v | true => Nat | false => Bool`: a type `3` inhabits exactly where `v` reduces to `true`.
fn family(v: &str) -> String {
    fill!(
        "#{goal = Type} match ${v} | false => #BoolType | true => #NatType end",
        v
    )
}

/// A case value is bound at its own type, which its case's targets give it. `s(p) : Ix(p + 1)` matched against `subject : Ix(a + b)` leaves `a + b ~ p + 1` standing, an index the unifier does not take apart, so `subject` stands for `s(p) : Ix(p + 1)` where its own type is `Ix(a + b)`, and the arm hands it to `need`, whose parameter is at the targets, at the type the value has.
#[test]
fn a_case_value_is_bound_at_its_own_type() {
    let mut certifier = certifier();
    declare(&mut certifier, "Ix", "i: #NatType", "Type", &[SUCCESSOR]);
    opaque(
        &mut certifier,
        "need",
        &fill!(
            "(k: #NatType, v: ${ix}) -> #NatType",
            ix = family_at("Ix", "#Nat(Succ(1, k))")
        ),
    );
    let [matched] = under(
        &mut certifier,
        &fill!(
            "a: #NatType, b: #NatType, subject: ${ix}",
            ix = family_at("Ix", "#NatAdd(a, b)")
        ),
        &fill!(
            "${matched},",
            matched = eliminating("Ix", "#NatType", &["s(p) => /need(p, subject)"])
        ),
    );

    assert_eq!(infer(&mut certifier, &matched), Ok(term("#NatType")));
}

/// `match c | false => Nat | true => {}`, the unit type at `unit` and `Nat` at the other case: where a split re-types `p, q` at it, any two of them are one by the type's shape.
fn carried(unit: bool) -> String {
    let (at_false, at_true) = match unit {
        true => ("#NatType", "{}"),
        false => ("{}", "#NatType"),
    };

    fill!(
        "#{goal = Type} match c | false => ${at_false} | true => ${at_true} end",
        at_false,
        at_true
    )
}

/// `family(k(0))`, which the guard below answers only where its spelling was settled as `k(0)`.
fn claimed() -> String {
    family("k(0)")
}

/// `let u : family(k(0)) = 3; 0`, typed where the split has made the guard `k(0)`.
fn settles() -> String {
    fill!("(let u: ${claimed} = 3; 0)", claimed = claimed())
}

/// `let z : family(k(0)) = 3; 0`, typed where the split no longer stands.
fn asks() -> String {
    fill!("(let z: ${claimed} = 3; 0)", claimed = claimed())
}

/// `let w : Nat = split; asks`.
fn after(split: &str) -> String {
    fill!(
        "(let w: #NatType = ${split}; ${asks})",
        split,
        asks = asks()
    )
}

/// `match asked == 0 | false => k(1) | true => k(0) end`: the guard, `k(0)` exactly where the equation that assumes another term nought answers `asked`, which is where the two are one.
fn read(asked: &str) -> String {
    fill!(
        "#{goal = #BoolType} match #NatEql(${asked}, 0) | false => k(1) | true => k(0) end",
        asked
    )
}

/// `match assumed | 0 => (match read(asked) | false => 0 | true => arm end) | _ + 1 => 0 end`: `arm` under the equation that `assumed` is nought and the guard over `asked`.
fn assuming(assumed: &str, asked: &str, arm: &str) -> String {
    fill!(
        "#{goal = #NatType} match ${assumed} | 0 => (#{goal = #NatType} match ${read} | false => 0 | true => ${arm} end) | pred + 1 => 0 end",
        assumed,
        read = read(asked),
        arm
    )
}

/// `(c, d, h, k, p, q) => assuming`, over the split variable `c`, a second variable `d`, `h : (carried, carried) -> Nat`, `k : (Nat) -> Bool` and `p, q : carried`.
fn under_the_guard(unit: bool, assumed: &str, asked: &str, arm: &str) -> Term {
    term(&fill!(
        "(c: #BoolType, d: #BoolType, h: (x: ${carried}, y: ${carried}) -> #NatType, k: (n: #NatType) -> #BoolType, p: ${carried}, q: ${carried}) => ${assuming}",
        carried = carried(unit),
        assuming = assuming(assumed, asked, arm)
    ))
}

/// The board's unit guard, `h(q, p)` nought where `h(p, q)` is, over `arm`: the two are one call where `p` and `q` are one, and each names both, since an equation is asked of no form that names a variable its key does not.
fn guarding(unit: bool, arm: &str) -> Term {
    under_the_guard(unit, "h(p, q)", "h(q, p)", arm)
}

/// `match c | false => 0 | true => arm end`.
fn split(arm: &str) -> String {
    fill!(
        "#{goal = #NatType} match c | false => 0 | true => ${arm} end",
        arm
    )
}

/// A refusal of the forged term by the mismatch the guard's question leaves unanswered after the split.
fn refused_after_the_split(verdict: Result<Term, Error>) -> bool {
    matches!(verdict, Err(Error::Mismatch { .. }))
}

/// A guard settled where a split re-types its operands at the unit type answers a term inside a lambda there, and nothing after the split: `((u : family(k(0))) => 0)(3)` in the split's arm, and `family(k(0))` asked once `c` is open again. The control is the lambda alone, which the split's spelling answers.
#[test]
fn a_guard_settled_in_a_lambda_inside_a_split_answers_nothing_after_the_split() {
    let lambda = split(&fill!("((u: ${claimed}) => 0)(3)", claimed = claimed()));

    assert!(infer(&mut certifier(), &guarding(true, &lambda)).is_ok());
    assert!(refused_after_the_split(infer(
        &mut certifier(),
        &guarding(true, &after(&lambda))
    )));
}

/// The same guard settled under an arm nested in the split, on a second variable the guard does not read: the nested arm restates the guard again, and what the split re-typed is read there as in the split itself.
#[test]
fn a_guard_settled_under_an_arm_nested_in_a_split_answers_nothing_after_the_split() {
    let nested = split(&fill!(
        "#{goal = #NatType} match d | false => 0 | true => ${settles} end",
        settles = settles()
    ));

    assert!(infer(&mut certifier(), &guarding(true, &nested)).is_ok());
    assert!(refused_after_the_split(infer(
        &mut certifier(),
        &guarding(true, &after(&nested))
    )));
}

/// The same guard settled beside a `let` bound under the split, `let r : carried = p`, which the split's solution binds at the unit type.
#[test]
fn a_guard_settled_beside_a_let_bound_under_a_split_answers_nothing_after_the_split() {
    let bound = split(&fill!(
        "(let r: ${carried} = p; ${settles})",
        carried = carried(true),
        settles = settles()
    ));

    assert!(infer(&mut certifier(), &guarding(true, &bound)).is_ok());
    assert!(refused_after_the_split(infer(
        &mut certifier(),
        &guarding(true, &after(&bound))
    )));
}

/// A guard settled in one arm of a split answers nothing in its sibling: the operands are units at `c = false`, the arm the certifier types first, and numbers at `c = true`, where `family(k(0))` is asked.
#[test]
fn a_guard_settled_in_one_arm_of_a_split_answers_nothing_in_the_other() {
    let both = |sibling: &str| {
        fill!(
            "#{goal = #NatType} match c | false => ${settles} | true => ${sibling} end",
            settles = settles(),
            sibling
        )
    };

    assert!(infer(&mut certifier(), &guarding(false, &both("0"))).is_ok());
    assert!(refused_after_the_split(infer(
        &mut certifier(),
        &guarding(false, &both(&asks()))
    )));
}

/// A guard whose operands meet the re-typed binders only as the arms of a stuck elimination, `h(m(p), m(q))` against `h(m(q), m(p))` with `m(x)` for `match d | true => x | false => x end`, where conversion reads the binders' type off the binders themselves: what the split decided of them is the split's alone. The elimination's goal spells the binders' type, so the guard names the split's variable and is restated by the variable it names, before any type is read.
#[test]
fn a_guard_over_eliminations_of_re_typed_binders_answers_nothing_after_the_split() {
    let measured = |x: &str| {
        fill!(
            "#{goal = ${carried}} match d | false => ${x} | true => ${x} end",
            carried = carried(true),
            x
        )
    };
    let call = |x: &str, y: &str| {
        fill!(
            "h(${left}, ${right})",
            left = measured(x),
            right = measured(y)
        )
    };
    let forged = |arm: &str| under_the_guard(true, &call("p", "q"), &call("q", "p"), arm);

    assert!(infer(&mut certifier(), &forged(&split(&settles()))).is_ok());
    assert!(refused_after_the_split(infer(
        &mut certifier(),
        &forged(&after(&split(&settles())))
    )));
}

/// `(A, B : Type, p : SameType(former(A), former(B))) => match p | same(z) => same(A) end`, the former applied at `${at_a}` and `${at_b}`.
const LEARNED_THROUGH: &str = "(A: Type, B: Type, p: #{node = InductType} /SameType()(${at_a}, ${at_b})) => #{goal = #{node = InductType} /SameType()(A, B), cases = {family = /SameType}} match p | same(z) => #{node = Variant} /SameType/same(A) end";

/// An equation between two types one former builds teaches an arm nothing of what the former was applied to: inversion takes nothing apart, and the elaborator, which takes apart what a constructor or a literal built, has no function that reads a type former's argument, so an injective type constructor, the half of Hur's route to `False` that excluded middle or impredicativity completes, is nowhere a case's lesson. Asked of an intrinsic former, `List`, of a declared family, of an opaque global and of a function type; the control is the equation between the two variables themselves, which the arm solves.
#[test]
fn an_equation_between_two_types_one_former_builds_teaches_an_arm_nothing_of_their_arguments() {
    let mut certifier = certifier();
    // `SameType : (Type, Type) -> Prop | same(z : Type) : (z, z)`.
    declare(
        &mut certifier,
        "SameType",
        "i: Type, j: Type",
        "Prop",
        &["same(z: Type): (z, z)"],
    );
    declare(&mut certifier, "Former", "i: Type", "Type", &[]);
    opaque(&mut certifier, "F", "(x: Type) -> Type");
    let learned_through = |former: &str| {
        let at = |t: &str| fill!(former, t);
        term(&fill!(LEARNED_THROUGH, at_a = at("A"), at_b = at("B")))
    };

    for (label, former) in [
        ("List", "#ListType(${t})"),
        ("a declared family", "#{node = InductType} /Former()(${t})"),
        ("an opaque global", "/F(${t})"),
        ("a function type", "(x: ${t}) -> #NatType"),
    ] {
        assert!(
            matches!(
                infer(&mut certifier, &learned_through(former)),
                Err(Error::Mismatch { .. })
            ),
            "{label}: the arm learned what the former was applied to"
        );
    }
    assert!(infer(&mut certifier, &learned_through("${t}")).is_ok());
}

/// A type that is a proposition only under an arm is a type there and nowhere else: over `S(c) = match c | false => Type | true => Prop` and `F(c) = match c | false => Nat | true => Unit` at the goal `S(c)`, a binder at `F(c)` with `c` open is refused, its type's sort a stuck elimination, so nothing irrelevance grants a value of it inside the arm reaches a binder, a goal, a field or a result outside it. The control binds one at `c = true`, inside the split.
#[test]
fn a_binder_at_a_type_whose_sort_an_arm_decides_is_refused_outside_the_arm() {
    let mut certifier = certifier();
    declare(&mut certifier, "Unit", "", "Prop", &["unit()"]);
    let proposition_at = fill!(
        "#{goal = #{goal = #{level = 1} Type} match c | false => Type | true => Prop end} match c | false => #NatType | true => ${unit} end",
        unit = family_at("Unit", "")
    );

    let outside = term(&fill!(
        "(c: #BoolType, x: ${proposition_at}) => 0",
        proposition_at
    ));
    assert!(matches!(
        infer(&mut certifier, &outside),
        Err(Error::NotASort(_))
    ));

    let inside = term(&fill!(
        "(c: #BoolType) => #{goal = #NatType} match c | false => 1 | true => ((x: ${proposition_at}) => 0)(#{node = Variant} /Unit/unit()) end",
        proposition_at
    ));
    assert!(infer(&mut certifier, &inside).is_ok());
}

/// The board's unit guard settled under an arm whose case solves the split variable by index inversion rather than by a split on the variable itself: `Is : (Bool) -> Type | yes : (true) | no : (false)`, and `e : Is(c)` matched, its `yes` arm refining `c` to `true` and re-typing `p, q` at the unit type there.
#[test]
fn a_guard_settled_where_inversion_solves_its_operands_type_answers_nothing_after_the_match() {
    let mut certifier = certifier();
    declare(
        &mut certifier,
        "Is",
        "i: #BoolType",
        "Type",
        &["yes(): (true)", "no(): (false)"],
    );
    let inverted = |arm: &str| {
        fill!(
            "#{goal = #NatType, cases = {family = /Is}} match e | yes() => ${arm} | no() => 0 end",
            arm
        )
    };
    let forged = |arm: &str| {
        term(&fill!(
            "(c: #BoolType, h: (x: ${carried}, y: ${carried}) -> #NatType, k: (n: #NatType) -> #BoolType, p: ${carried}, q: ${carried}, e: ${is}) => ${assuming}",
            carried = carried(true),
            is = family_at("Is", "c"),
            assuming = assuming("h(p, q)", "h(q, p)", arm)
        ))
    };

    assert!(infer(&mut certifier, &forged(&inverted(&settles()))).is_ok());
    assert!(refused_after_the_split(infer(
        &mut certifier,
        &forged(&after(&inverted(&settles())))
    )));
}
