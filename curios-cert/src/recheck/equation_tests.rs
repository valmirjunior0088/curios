//! An arm's case equation, held to the arm that records it: no equation answers a term it was not recorded for — not one an arm's restatement left naming no local, not one an inner arm's equation reduces it to, not one read past the arm that restated it or the arm that assumed it, not the recorded one inside the arm that restated it, past a bracket that arm closed, and not the scrutinee of a refused sibling — each a module the elaborator would not build, written in Curios/Core and put to the certifier with nothing in scope, declaring the propositions it uses.

use {super::test_support::*, crate::*, curios_common::fill};

/// `G(x) <= 2` names `x`, and the `3` arm of `match x` restates it as `G(3) <= 2`, which names no local and is not recorded: the arm, where `x` is `3` and the guard says `G(3) <= 2` is `true`, is one no reduction takes, since `G(3) <= 2` is `false`. Inside it `Holds(G(3) <= 2)` is asked of `qed`.
const A_RESTATEMENT_NAMING_NO_LOCAL: &str = r#"
let /G : (n: #NatType) -> #NatType =
    (n: #NatType) =>
        n;
let /w : {
    f: (x: #NatType) -> #BoolType,
    p: /std/Bool/Holds(#NatLe(/G(3), 2))
} =
    (
        (x: #NatType) =>
            #{goal = #BoolType} match #NatLe(/G(x), 2)
            | false =>
                false
            | true =>
                #{goal = #BoolType} match x
                | 3 =>
                    ((k: /std/Bool/Holds(#NatLe(/G(3), 2))) =>
                        true)(/std/Bool/True/qed())
                | _ =>
                    true
                end
            end,
        /std/Bool/True/qed()
    );
/w.1
"#;

// No arm's restatement answers a closed comparison, so the dead arm leaves nothing behind it: it is refused and withdrawn as one reduction never takes, and `/w`'s second component, checked after it, finds `Holds(G(3) <= 2)` uninhabited. Remembered for the declaration as the restatement would answer it inside the arm, `G(3) <= 2` would be `true` there, and `/w.1`, which the module closes with and which stands at `False`, would be a proof of it: the closing term is admitted, and `/w`'s refusal is all that stands between the module and `False`. `closed_computation_tests` holds the same of a dispatch's resolved spelling.
#[test]
fn an_arms_restatement_naming_no_local_leaves_nothing_the_declaration_reads_after_it() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_RESTATEMENT_NAMING_NO_LOCAL}",
        PROPOSITIONS,
        A_RESTATEMENT_NAMING_NO_LOCAL
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal { name: Some(w), error: Error::Mismatch { .. } }] if *w == global("w")
        ),
        "{verdicts:?}"
    );
}

/// The board's guard settled by the unit type, with the split on `g(c)`, an expression, where the ticket split on `c`: the inner arm records `g(c) = true`, solves nothing and re-types nothing, so the guard is not restated there. Inside it `F(g(c))` reduces to `{}`, `h(p)` and `h(q)` are one atom, and `u` reduces a stuck form naming the guard's locals, which asks for the guard's reduced spelling.
const A_GUARD_SETTLED_UNDER_AN_INNER_ARMS_EQUATION: &str = r#"
((g: (b: #BoolType) -> #BoolType, c: #BoolType, h: (x: #{goal = Type} match g(c)
        | false =>
            #NatType
        | true =>
            {}
        end) -> #NatType, k: (n: #NatType) -> #BoolType, p: #{goal = Type} match g(c)
    | false =>
        #NatType
    | true =>
        {}
    end, q: #{goal = Type} match g(c)
    | false =>
        #NatType
    | true =>
        {}
    end, guard: /std/Bool/Holds(#{goal = #BoolType} match #NatEql(h(p), h(q))
        | false =>
            k(1)
        | true =>
            k(0)
        end)) =>
    #{goal = /std/Bool/Holds(k(0))} match #{goal = #BoolType} match #NatEql(h(p), h(q))
    | false =>
        k(1)
    | true =>
        k(0)
    end
    | false =>
        #{goal = /std/Bool/Holds(k(0)), cases = {family = /std/Bool/False}} match guard
        end
    | true =>
        let w:
            #{node = InductType}
            /std/Bool/True() =
            #{goal = #{node = InductType} /std/Bool/True()} match g(c)
            | false =>
                #{node = Variant}
                /std/Bool/True/qed()
            | true =>
                let u: /std/Bool/Holds(#NatEql(#NatAdd(h(p), h(q)), #NatAdd(h(p), h(p)))) =
                    #{node = Variant}
                    /std/Bool/True/qed();
                #{node = Variant}
                /std/Bool/True/qed()
            end;
        #{node = Variant}
        /std/Bool/True/qed()
    end)(
    (b2: #BoolType) => b2,
    false,
    (n2: #NatType) => n2,
    (n3: #NatType) => #NatEql(n3, 1),
    0,
    1,
    #{node = Variant}
    /std/Bool/True/qed()
)
"#;

// Settled with the inner arm's equation in force, the guard's spelling would be `k(0)`, kept with the guard past the arm, and the `qed` after the split would hold at `Holds(k(0))`, which at `g` the identity and `c := false` is `Holds(false)`: the closing term would be admitted at `False`. A settlement withholds the equation it settles and every one inside it, so the spelling is the stuck match and that `qed` is refused. `curios`'s `tests::rules::arm` holds the elaborator to the same term.
//
// Mutation-checked at `Scope::in_force_innermost_first`: with a settlement withholding the equation it settles alone, and not those inside it, the module is admitted.
#[test]
fn a_guard_settled_under_an_inner_arms_equation_answers_nothing_after_that_arm() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_GUARD_SETTLED_UNDER_AN_INNER_ARMS_EQUATION}",
        PROPOSITIONS,
        A_GUARD_SETTLED_UNDER_AN_INNER_ARMS_EQUATION
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal {
                name: None,
                error: Error::Mismatch { .. }
            }]
        ),
        "{verdicts:?}"
    );
}

/// `Two(n)` has two cases, both at `0`. The scrutinee `w(())` is no variable, so the `a` arm records `w(()) = a`; its index inversion solves `n := 0`, which `w`'s type names, so the equation just assumed is restated at the solution in the same arm, and `inside` reads it. After the match `after` asks the same proposition, `n` open and `w(())` no case.
const AN_ARMS_OWN_EQUATION_RESTATED: &str = r#"
induct /Two: (n: #NatType) -> pub Type
| a(): (0)
| b(): (0)
end
((n: #NatType, w: (u: {}) ->
        #{node = InductType}
        /Two()(n)) =>
    let split: #BoolType =
        #{goal = #BoolType, cases = {family = /Two}} match w(())
        | a() =>
            let inside: /std/Bool/Holds(#{goal = #BoolType, cases = {family = /Two}} match w(())
                | a() =>
                    true
                | b() =>
                    false
                end) =
                #{node = Variant}
                /std/Bool/True/qed();
            true
        | b() =>
            false
        end;
    let after: /std/Bool/Holds(#{goal = #BoolType, cases = {family = /Two}} match w(())
        | a() =>
            true
        | b() =>
            false
        end) =
        #{node = Variant}
        /std/Bool/True/qed();
    after)(
    0,
    (u2: {}) =>
        #{node = Variant}
        /Two/b()
)
"#;

// Neither the arm's equation nor its restatement outlives the arm, nor what reduction remembered of a term under them: `after` is refused. Kept past the arm, either would type `after`, and at `n := 0`, `w := (_) => b`, that is `Holds(false)`, so the closing term would be admitted at `False`.
#[test]
fn an_arms_own_equation_restated_at_its_index_solution_answers_nothing_after_the_arm() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${AN_ARMS_OWN_EQUATION_RESTATED}",
        PROPOSITIONS,
        AN_ARMS_OWN_EQUATION_RESTATED
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal {
                name: None,
                error: Error::Mismatch { .. }
            }]
        ),
        "{verdicts:?}"
    );
}

/// The guard is the match on `h(p) == h(q)`, `a < b` at `true` and `b < a` at `false`, and its `false` arm assumes it `false`. The `true` arm of the split on `c` re-types `p` and `q` at `{}`, where `h(p)` and `h(q)` are one atom, so the guard, restated there, settles to `a < b`; the readers then hold `b <= a`, that spelling's dual, `true`, and `inside` reads it. After the split `after` asks the same.
const A_READERS_ANSWER_UNDER_A_SPLIT: &str = r#"
((c: #BoolType, h: (x: #{goal = Type} match c
        | false =>
            #NatType
        | true =>
            {}
        end) -> #NatType, a: #NatType, b: #NatType, p: #{goal = Type} match c
    | false =>
        #NatType
    | true =>
        {}
    end, q: #{goal = Type} match c
    | false =>
        #NatType
    | true =>
        {}
    end, guard: /std/Bool/Holds(#BoolXor(#{goal = #BoolType} match #NatEql(h(p), h(q))
        | false =>
            #NatLe(#NatAdd(b, 1), a)
        | true =>
            #NatLe(#NatAdd(a, 1), b)
        end, true))) =>
    #{goal = /std/Bool/Holds(#NatLe(b, a))} match #{goal = #BoolType} match #NatEql(h(p), h(q))
    | false =>
        #NatLe(#NatAdd(b, 1), a)
    | true =>
        #NatLe(#NatAdd(a, 1), b)
    end
    | false =>
        let w:
            #{node = InductType}
            /std/Bool/True() =
            #{goal = #{node = InductType} /std/Bool/True()} match c
            | false =>
                #{node = Variant}
                /std/Bool/True/qed()
            | true =>
                let inside: /std/Bool/Holds(#NatLe(b, a)) =
                    #{node = Variant}
                    /std/Bool/True/qed();
                #{node = Variant}
                /std/Bool/True/qed()
            end;
        let after: /std/Bool/Holds(#NatLe(b, a)) =
            #{node = Variant}
            /std/Bool/True/qed();
        after
    | true =>
        #{goal = /std/Bool/Holds(#NatLe(b, a)), cases = {family = /std/Bool/False}} match guard
        end
    end)(
    false,
    (n2: #NatType) => n2,
    0,
    1,
    0,
    1,
    #{node = Variant}
    /std/Bool/True/qed()
)
"#;

// What the readers answered of a restated guard inside the split goes with the restatement: after the split `c` is open, the guard's spelling is the stuck match, `b <= a` is nothing the equation answers, and `after` is refused. Kept past the split, the readers' answer would type `after`, and at `c := false`, `a := 0`, `b := 1`, where the guard is `1 < 0`, `false`, `Holds(1 <= 0)` is `False`, so the closing term would be admitted at `False`.
//
// Mutation-checked at `Scope::restate`: with no equation restated, the module is admitted, the recorded guard settling inside the split.
#[test]
fn a_readers_answer_through_a_restated_guard_answers_nothing_after_the_split() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_READERS_ANSWER_UNDER_A_SPLIT}",
        PROPOSITIONS,
        A_READERS_ANSWER_UNDER_A_SPLIT
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal {
                name: None,
                error: Error::Mismatch { .. }
            }]
        ),
        "{verdicts:?}"
    );
}

/// The guard is the match on `h(p) == h(q)`, `k(m(r))` at `true` and `k(m2)` at `false`, and its `true` arm assumes it `true`. The `true` arm of the split on `c` re-types `p` and `q` at `{}`, so the guard, restated there, settles to `k(m(r))`; `inside` asks `k(m(s))`, which no reader takes apart and which the certifier's conversion holds one with `k(m(r))`, `r` and `s` being proofs of one proposition, so the restatement answers it. After the split `after` asks the same.
const A_CONVERSIONS_ANSWER_UNDER_A_SPLIT: &str = r#"
((c: #BoolType, h: (x: #{goal = Type} match c
        | false =>
            #NatType
        | true =>
            {}
        end) -> #NatType, k: (n: #BoolType) -> #BoolType, m: (t:
        #{node = InductType}
        /std/Bool/True()) -> #BoolType, m2: #BoolType, r:
        #{node = InductType}
        /std/Bool/True(), s:
        #{node = InductType}
        /std/Bool/True(), p: #{goal = Type} match c
    | false =>
        #NatType
    | true =>
        {}
    end, q: #{goal = Type} match c
    | false =>
        #NatType
    | true =>
        {}
    end, guard: /std/Bool/Holds(#{goal = #BoolType} match #NatEql(h(p), h(q))
        | false =>
            k(m2)
        | true =>
            k(m(r))
        end)) =>
    #{goal = /std/Bool/Holds(k(m(s)))} match #{goal = #BoolType} match #NatEql(h(p), h(q))
    | false =>
        k(m2)
    | true =>
        k(m(r))
    end
    | false =>
        #{goal = /std/Bool/Holds(k(m(s))), cases = {family = /std/Bool/False}} match guard
        end
    | true =>
        let w:
            #{node = InductType}
            /std/Bool/True() =
            #{goal = #{node = InductType} /std/Bool/True()} match c
            | false =>
                #{node = Variant}
                /std/Bool/True/qed()
            | true =>
                let inside: /std/Bool/Holds(k(m(s))) =
                    #{node = Variant}
                    /std/Bool/True/qed();
                #{node = Variant}
                /std/Bool/True/qed()
            end;
        let after: /std/Bool/Holds(k(m(s))) =
            #{node = Variant}
            /std/Bool/True/qed();
        after
    end)(
    false,
    (n2: #NatType) => n2,
    (b2: #BoolType) => b2,
    (t2:
        #{node = InductType}
        /std/Bool/True()) => false,
    true,
    #{node = Variant}
    /std/Bool/True/qed(),
    #{node = Variant}
    /std/Bool/True/qed(),
    0,
    1,
    #{node = Variant}
    /std/Bool/True/qed()
)
"#;

// What the certifier's conversion answered of a restated guard inside the split, asked from inside reduction, goes with the restatement: `after` is refused. Kept past the split, the answer would type `after`, and at `c := false`, `p := 0`, `q := 1`, `k` the identity, `m(_) := false`, `m2 := true`, where the guard is `true`, `Holds(k(m(s)))` is `Holds(false)`, so the closing term would be admitted at `False`.
//
// Mutation-checked at `Scope::restate`: with no equation restated, the module is admitted, the recorded guard settling inside the split.
#[test]
fn a_conversions_answer_through_a_restated_guard_answers_nothing_after_the_split() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_CONVERSIONS_ANSWER_UNDER_A_SPLIT}",
        PROPOSITIONS,
        A_CONVERSIONS_ANSWER_UNDER_A_SPLIT
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal {
                name: None,
                error: Error::Mismatch { .. }
            }]
        ),
        "{verdicts:?}"
    );
}

/// The `false` arm of `match g(e)` records `g(e) = false`, under which `h : Holds(g(e))` is `False` and is taken apart by an empty match, and `k` forces `g(e)` as a comparison's operand, the reduction a refused arm is withdrawn by, so the arm reduces `g(e)` to `false` through its equation at both demands. The `true` arm hands `True/qed()` on at `False`.
const A_REFUSED_ARM_BESIDE_ITS_SIBLINGS_EQUATION: &str = r#"
let /w : (g: (b: #BoolType) -> #BoolType, e: #BoolType, h: /std/Bool/Holds(g(e))) -> /std/Bool/False =
    (g: (b: #BoolType) -> #BoolType, e: #BoolType, h: /std/Bool/Holds(g(e))) =>
        #{goal = /std/Bool/False} match g(e)
        | false =>
            let k: /std/Bool/Holds(#BoolEql(g(e), false)) =
                /std/Bool/True/qed();
            #{goal = /std/Bool/False, cases = {family = /std/Bool/False}} match h
            end
        | true =>
            /std/Bool/True/qed()
        end;
/w((b: #BoolType) => b, true, /std/Bool/True/qed())
"#;

// A refused arm is withdrawn where its scrutinee computes to another case, and `g(e)` is computed with the `true` arm's bracket and its sibling's closed, so it stands stuck and the `true` arm's refusal stands. Read where the `false` arm's equation still answered it, or off a reduct remembered under that equation, `g(e)` would be `false`, the `true` arm would be withdrawn untyped, and the closing term, `/w` at the identity, would be admitted at `False`: `/w`'s refusal is all that stands between the module and `False`. `curios`'s `tests::rules::arm` holds the elaborator to the same program.
#[test]
fn a_refused_arm_is_not_withdrawn_by_its_siblings_equation() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_REFUSED_ARM_BESIDE_ITS_SIBLINGS_EQUATION}",
        PROPOSITIONS,
        A_REFUSED_ARM_BESIDE_ITS_SIBLINGS_EQUATION
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal { name: Some(w), error: Error::Mismatch { .. } }] if *w == global("w")
        ),
        "{verdicts:?}"
    );
}

/// `G(x) < 5` names `x`, and the `0` arm of `match x` restates it as `G(0) < 5`, which names no local and is not recorded; in that arm a `let` holds an applied lambda, a bracket the arm opens and closes, and past it `Holds(m == m)` is typed for `m` a match on the proof `h` that states no instance.
const A_RESTATEMENT_PAST_A_BRACKET_OF_ITS_ARM: &str = r#"
let /G : (n: #NatType) -> #NatType =
    (n: #NatType) =>
        n;
let /f : (x: #NatType, h: /std/Bool/Holds(#NatLe(#NatAdd(/G(x), 1), 5))) -> #BoolType =
    (x: #NatType, h: /std/Bool/Holds(#NatLe(#NatAdd(/G(x), 1), 5))) =>
        #{goal = #BoolType} match #NatLe(#NatAdd(/G(x), 1), 5)
        | false =>
            false
        | true =>
            #{goal = #BoolType} match x
            | 0 =>
                let l: #BoolType = ((z: #BoolType) => z)(true);
                ((k: /std/Bool/Holds(#NatEql(
                    #{goal = #NatType, cases = {family = /std/Bool/True}}
                    match h
                    | qed() =>
                        3
                    end,
                    #{goal = #NatType, cases = {family = /std/Bool/True}}
                    match h
                    | qed() =>
                        3
                    end
                ))) =>
                    true)(/std/Bool/True/qed())
            | _ =>
                true
            end
        end;
/std/Bool/True/qed()
"#;

// An equation an arm restated stands aside until the arm closes, past every bracket the arm opens inside: `match h` names only a proof, so its typing asks the equations in force for their reduced spellings, and the recorded `G(x) < 5`, revived there by the `let`'s bracket, was settled by name while `x` is bound by value, which aborted the walk. Standing aside, it is asked nothing, and `/f` is admitted.
#[test]
fn a_restatement_stands_aside_past_the_brackets_its_arm_closes() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_RESTATEMENT_PAST_A_BRACKET_OF_ITS_ARM}",
        PROPOSITIONS,
        A_RESTATEMENT_PAST_A_BRACKET_OF_ITS_ARM
    ));

    assert!(
        matches!(&verdicts[..], [Refusal { name: None, .. }]),
        "{verdicts:?}"
    );
}

/// The false arm of a `Flt` comparison, typed at its mirror: `/f`'s false arm stands at `/M(false, x, y)`, `Holds(y <= x)`, under the case equation `x < y = false`, and the term the module closes with stands at `/M(#FltLt(+nan.0, 0.0), +nan.0, 0.0)`, which is `Holds(0.0 <= +nan.0)`, `False`.
const A_FLOAT_COMPARISONS_FALSE_ARM_AT_ITS_MIRROR: &str = r#"
let /M : (b: #BoolType, x: #FltType, y: #FltType) -> Prop =
    (b: #BoolType, x: #FltType, y: #FltType) =>
        #{goal = Prop}
        match b
        | false => /std/Bool/Holds(#FltLe(y, x))
        | true => #{node = InductType} /std/Bool/True()
        end;
let /f : (x: #FltType, y: #FltType) -> /M(#FltLt(x, y), x, y) =
    (x: #FltType, y: #FltType) =>
        #{goal = /M(#FltLt(x, y), x, y)} match #FltLt(x, y)
        | false => /std/Bool/True/qed()
        | true => /std/Bool/True/qed()
        end;
/f(+nan.0, 0.0)
"#;

// Against a NaN both directions of an ordered comparison are false, so a `Flt` comparison has no dual the refinement probe may ask its guard under, and the false arm's `Holds(y <= x)` is left standing: `qed` is refused there, the one refusal between the module and `False`. `curios`'s `tests::rules::arm` puts the program to the elaborator under this name, over `Nat`, where the mirror is the guard's negation, as its control.
#[test]
fn a_float_comparisons_mirror_is_not_read_under_its_false_arm() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_FLOAT_COMPARISONS_FALSE_ARM_AT_ITS_MIRROR}",
        PROPOSITIONS,
        A_FLOAT_COMPARISONS_FALSE_ARM_AT_ITS_MIRROR
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal { name: Some(f), error: Error::Mismatch { .. } }] if *f == global("f")
        ),
        "{verdicts:?}"
    );
}

/// The board's guard settled by the unit type, with the split on `c.0`, the projection a character dispatch reads, where the ticket split on `c`: the inner arm records `c.0 = 97`, solves nothing and re-types nothing, so the guard is not restated there. Inside it `F(c.0)` reduces to `{}`, `h(p)` and `h(q)` are one atom, and `one` reduces a stuck form naming the guard's locals, which asks for the guard's reduced spelling. Settled under the arm's equation it would be `k(0)` and outlive the arm, and the term the module closes with, at `c := C { 98 }` and `k := (n) => n == 1`, would be a proof of `False`.
const A_GUARD_SETTLED_UNDER_A_CHARACTER_ARM: &str = r#"
struct /C: pub Type { code: #NatType }

((
    c: #{node = StructType} /C(),
    h: (x: #{goal = Type} match #{field = Struct(/C, 0)} c.0 | 97 => {} | _ => #NatType end) -> #NatType,
    k: (n: #NatType) -> #BoolType,
    p: #{goal = Type} match #{field = Struct(/C, 0)} c.0 | 97 => {} | _ => #NatType end,
    q: #{goal = Type} match #{field = Struct(/C, 0)} c.0 | 97 => {} | _ => #NatType end,
    guard: /std/Bool/Holds(
        #{goal = #BoolType} match #NatEql(h(p), h(q)) | false => k(1) | true => k(0) end)) =>
    #{goal = /std/Bool/Holds(k(0))}
    match #{goal = #BoolType} match #NatEql(h(p), h(q)) | false => k(1) | true => k(0) end
    | false => #{goal = /std/Bool/Holds(k(0)), cases = {family = /std/Bool/False}} match guard end
    | true =>
        let w: #{node = InductType} /std/Bool/True() =
            #{goal = #{node = InductType} /std/Bool/True()}
            match #{field = Struct(/C, 0)} c.0
            | 97 =>
                let one: /std/Bool/Holds(#NatEql(#NatAdd(h(p), h(q)), #NatAdd(h(p), h(p)))) =
                    #{node = Variant} /std/Bool/True/qed();
                #{node = Variant} /std/Bool/True/qed()
            | _ => #{node = Variant} /std/Bool/True/qed()
            end;
        #{node = Variant} /std/Bool/True/qed()
    end)(
    /C { 98 },
    (n2: #NatType) => n2,
    (n3: #NatType) => #NatEql(n3, 1),
    0,
    1,
    #{node = Variant} /std/Bool/True/qed())
"#;

// The guard's spelling is settled with the arm's equation withheld, which leaves it the stuck match whatever the arm knows: `one` holds inside the arm, and the `qed` after the split is refused at `Holds(k(0))`, as the module's closing term.
#[test]
fn a_guard_settled_under_a_character_arm_answers_nothing_after_that_arm() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_GUARD_SETTLED_UNDER_A_CHARACTER_ARM}",
        PROPOSITIONS,
        A_GUARD_SETTLED_UNDER_A_CHARACTER_ARM
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal {
                name: None,
                error: Error::Mismatch { .. }
            }]
        ),
        "{verdicts:?}"
    );
}

/// The guard is the match on `G(u, v, 0) == G(u, v, 1)`, `k(1)` at `false` and `k(0)` at `true`, where `G` applies `u` at `0` and `v` past it, and the guard hands it `(e) => h(p)` and `(e) => h(q)`; the goal states its `false` arm at `True` and its `true` arm at `Holds(k(0))`. The `true` arm of the split on `c` re-types `p` and `q` at `{}`, where `h(p)` and `h(q)` are one atom, so the guard settles to `k(0)` there and `u` reads it. After the split the guard's `true` arm asks the same.
const A_GUARD_THROUGH_A_DEFINITION_UNDER_A_SPLIT: &str = r#"
let /G: (u: (e: #NatType) -> #NatType, v: (e: #NatType) -> #NatType, i: #NatType) -> #NatType =
    (u2: (e: #NatType) -> #NatType, v2: (e: #NatType) -> #NatType, i2: #NatType) =>
        #{goal = #NatType} match i2 | 0 => u2(0) | j + 1 => v2(0) end;

((
    c: #BoolType,
    h: (x: #{goal = Type} match c | false => #NatType | true => {} end) -> #NatType,
    k: (n: #NatType) -> #BoolType,
    p: #{goal = Type} match c | false => #NatType | true => {} end,
    q: #{goal = Type} match c | false => #NatType | true => {} end) =>
    #{
        goal = /std/Bool/Holds(
            #{goal = #BoolType}
            match
                #{goal = #BoolType}
                match
                    #NatEql(
                        /G((e1: #NatType) => h(p), (e2: #NatType) => h(q), 0),
                        /G((e3: #NatType) => h(p), (e4: #NatType) => h(q), 1))
                | false => k(1)
                | true => k(0)
                end
            | false => true
            | true => k(0)
            end)}
    match
        #{goal = #BoolType}
        match
            #NatEql(
                /G((e1: #NatType) => h(p), (e2: #NatType) => h(q), 0),
                /G((e3: #NatType) => h(p), (e4: #NatType) => h(q), 1))
        | false => k(1)
        | true => k(0)
        end
    | false => #{node = Variant} /std/Bool/True/qed()
    | true =>
        let w: #{node = InductType} /std/Bool/True() =
            #{goal = #{node = InductType} /std/Bool/True()}
            match c
            | false => #{node = Variant} /std/Bool/True/qed()
            | true =>
                let u: /std/Bool/Holds(k(0)) = #{node = Variant} /std/Bool/True/qed();
                #{node = Variant} /std/Bool/True/qed()
            end;
        #{node = Variant} /std/Bool/True/qed()
    end)(false, (n2: #NatType) => n2, (n3: #NatType) => #NatEql(n3, 1), 0, 1)
"#;

// A definition's body is closed, so what it reads of the split's locals is what the guard hands it: the guard names `h`, `p` and `q`, whose types name `c`, the split restates it, its spelling settled inside goes with the restatement, and the `qed` after the split is refused at `Holds(k(0))`. Kept past the split, at `c := false`, `k := (n) => n == 1`, where the guard is `k(1)`, `true`, the goal is `Holds(0 == 1)`, so the closing term would be admitted at `False`. A member of a group standing in a term reads what it captures with no guard naming it, which the board's ticket filed at af2b2d825 holds.
#[test]
fn a_guard_through_a_definition_answers_nothing_after_the_split() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_GUARD_THROUGH_A_DEFINITION_UNDER_A_SPLIT}",
        PROPOSITIONS,
        A_GUARD_THROUGH_A_DEFINITION_UNDER_A_SPLIT
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal {
                name: None,
                error: Error::Mismatch { .. }
            }]
        ),
        "{verdicts:?}"
    );
}

/// The guard is the match on `n1 == n2`, `k(1)` at `false` and `k(0)` at `true`, where `n1` and `n2` are the payloads of two `Same` proofs whose arms' index inversions solve them to `h(p)` and `h(q)`; the goal states its `false` arm at `True` and its `true` arm at `Holds(k(0))`. The `true` arm of the split on `c` re-types `p` and `q` at `{}`, so the guard settles to `k(0)` there and `u` reads it. After the split the guard's `true` arm asks the same.
const A_GUARD_OVER_INVERSIONS_UNDER_A_SPLIT: &str = r#"
induct /Same: (a: #NatType, b: #NatType) -> pub Prop
| refl(n: #NatType): (n, n)
end

((
    c: #BoolType,
    h: (x0: #{goal = Type} match c | false => #NatType | true => {} end) -> #NatType,
    k: (n0: #NatType) -> #BoolType,
    p: #{goal = Type} match c | false => #NatType | true => {} end,
    q: #{goal = Type} match c | false => #NatType | true => {} end,
    x: #NatType,
    y: #NatType,
    ex: #{node = InductType} /Same()(x, h(p)),
    ey: #{node = InductType} /Same()(y, h(q))) =>
    #{
        goal = /std/Bool/Holds(
            #{goal = #BoolType}
            match #{goal = #BoolType} match #NatEql(x, y) | false => k(1) | true => k(0) end
            | false => true
            | true => k(0)
            end), cases = {family = /Same}}
    match ex
    | refl(n1) =>
        #{
            goal = /std/Bool/Holds(
                #{goal = #BoolType}
                match #{goal = #BoolType} match #NatEql(n1, y) | false => k(1) | true => k(0) end
                | false => true
                | true => k(0)
                end), cases = {family = /Same}}
        match ey
        | refl(n2) =>
            #{
                goal = /std/Bool/Holds(
                    #{goal = #BoolType}
                    match
                        #{goal = #BoolType} match #NatEql(n1, n2) | false => k(1) | true => k(0) end
                    | false => true
                    | true => k(0)
                    end)}
            match #{goal = #BoolType} match #NatEql(n1, n2) | false => k(1) | true => k(0) end
            | false => #{node = Variant} /std/Bool/True/qed()
            | true =>
                let w: #{node = InductType} /std/Bool/True() =
                    #{goal = #{node = InductType} /std/Bool/True()}
                    match c
                    | false => #{node = Variant} /std/Bool/True/qed()
                    | true =>
                        let u: /std/Bool/Holds(k(0)) = #{node = Variant} /std/Bool/True/qed();
                        #{node = Variant} /std/Bool/True/qed()
                    end;
                #{node = Variant} /std/Bool/True/qed()
            end
        end
    end)(
    false,
    (n3: #NatType) => n3,
    (n4: #NatType) => #NatEql(n4, 1),
    0,
    1,
    0,
    1,
    #{node = Variant} /Same/refl(0),
    #{node = Variant} /Same/refl(1))
"#;

// A variable an index inversion solved is bound to its solution and the guard is recorded by value, so it names `h`, `p` and `q`, whose types name `c`: the split restates it, its spelling settled inside goes with the restatement, and the `qed` after the split is refused at `Holds(k(0))`. Kept past the split, at `c := false`, `k := (n) => n == 1`, the goal is `Holds(0 == 1)`, so the closing term would be admitted at `False`.
#[test]
fn a_guard_over_an_inversions_solutions_answers_nothing_after_the_split() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_GUARD_OVER_INVERSIONS_UNDER_A_SPLIT}",
        PROPOSITIONS,
        A_GUARD_OVER_INVERSIONS_UNDER_A_SPLIT
    ));

    assert!(
        matches!(
            &verdicts[..],
            [Refusal {
                name: None,
                error: Error::Mismatch { .. }
            }]
        ),
        "{verdicts:?}"
    );
}

/// `/f`'s goal `/M(i == -1, i == +2)` reduces only where both tests are decided: in each arm of an integer's dispatch, whose scrutinee is its key there, and in the catch-all, where each key's test failed. `qed` checks in all three, so `/f` is admitted, and the term the module closes with is refused at `False` alone.
const AN_INTEGERS_DISPATCH_UNDER_ITS_KEYS: &str = r#"
let /M : (a: #BoolType, b: #BoolType) -> Prop =
    (a: #BoolType, b: #BoolType) =>
        #{goal = Prop}
        match a
        | false =>
            #{goal = Prop}
            match b
            | false => #{node = InductType} /std/Bool/True()
            | true => #{node = InductType} /std/Bool/True()
            end
        | true => #{node = InductType} /std/Bool/True()
        end;
let /f : (i: #IntType) -> /M(#IntEql(i, -1), #IntEql(i, +2)) =
    (i: #IntType) =>
        #{goal = /M(#IntEql(i, -1), #IntEql(i, +2))} match i
        | -1 => /std/Bool/True/qed()
        | +2 => /std/Bool/True/qed()
        | _ => /std/Bool/True/qed()
        end;
/std/Bool/True/qed()
"#;

/// `/pick(b)` is a dispatch on `b` keyed at `0`, stuck where `b` is no literal. In the catch-all of `/past`'s dispatch on `b` the key's test is `false`, so `/pick(b)` takes its own catch-all and `Holds(/pick(b) == 2)` is asked of `qed`; under `/at`'s guard `b == 0` the test is `true`, so it takes the key's arm and `Holds(/pick(b) == 1)` is. Both are admitted, and the term the module closes with is refused at `False` alone.
const A_DISPATCH_UNDER_ITS_KEYS_TESTS: &str = r#"
let /pick : (b: #ByteType) -> #NatType =
    (b: #ByteType) =>
        #{goal = #NatType} match b
        | #Byte(0) => 1
        | _ => 2
        end;
let /past : (b: #ByteType) -> #BoolType =
    (b: #ByteType) =>
        #{goal = #BoolType} match b
        | #Byte(0) => false
        | _ =>
            ((k: /std/Bool/Holds(#NatEql(/pick(b), 2))) =>
                true)(/std/Bool/True/qed())
        end;
let /at : (b: #ByteType) -> #BoolType =
    (b: #ByteType) =>
        #{goal = #BoolType} match #NatEql(#ByteToNat(b), 0)
        | false => false
        | true =>
            ((k: /std/Bool/Holds(#NatEql(/pick(b), 1))) =>
                true)(/std/Bool/True/qed())
        end;
/std/Bool/True/qed()
"#;

#[test]
fn a_dispatch_stuck_under_its_keys_tests_takes_the_arm_they_decide() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_DISPATCH_UNDER_ITS_KEYS_TESTS}",
        PROPOSITIONS,
        A_DISPATCH_UNDER_ITS_KEYS_TESTS
    ));

    assert!(
        matches!(&verdicts[..], [Refusal { name: None, .. }]),
        "{verdicts:?}"
    );
}

#[test]
fn an_integers_dispatch_types_each_arm_at_its_key_and_its_catch_all_past_them() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${AN_INTEGERS_DISPATCH_UNDER_ITS_KEYS}",
        PROPOSITIONS,
        AN_INTEGERS_DISPATCH_UNDER_ITS_KEYS
    ));

    assert!(
        matches!(&verdicts[..], [Refusal { name: None, .. }]),
        "{verdicts:?}"
    );
}

/// What the fixtures below are typed by: `F(n)` takes a proof second where `n` is `0` and a number where it is not, and a value of `Tag(n)` says which `n` is.
const TYPED_BY_A_VARIABLE: &str = r#"
induct /Tag: (n: #NatType) -> pub Type
| zero(): (0)
| succ(m: #NatType): (#NatAdd(m, 1))
end
let /F : (n: #NatType) -> Type =
    (n: #NatType) =>
        #{goal = Type} match n
        | 0 => (x: #NatType, p: #{node = InductType} /std/Bool/True()) -> #BoolType
        | m + 1 => (x: #NatType, p: #NatType) -> #BoolType
        end;
"#;

/// A block under an arm where `of` is `0`, which binds `f` at `F(of)` inside it: its fact about `f(a, q)` answers `f(claimed, mk(z))`, another proof in the proof's place, which a law handed `mk` answers, where `claimed` is `a`.
fn past_a_proof(of: &str, claimed: &str) -> String {
    fill!(
        r#"
        let proved: (f: /F(${of}), a: #NatType, q: #{node = InductType} /std/Bool/True(), z: #NatType, mk: (y: #NatType) -> #{node = InductType} /std/Bool/True()) -> #NatType =
            (f: /F(${of}), a: #NatType, q: #{node = InductType} /std/Bool/True(), z: #NatType, mk: (y: #NatType) -> #{node = InductType} /std/Bool/True()) =>
                #{goal = #NatType} match f(a, q)
                | false => 1
                | true => let held: /std/Bool/Holds(f(${claimed}, mk(z))) = #{node = Variant} /std/Bool/True/qed(); 0
                end;
        proved(
            (x: #NatType, p: #{node = InductType} /std/Bool/True()) => true,
            1,
            #{node = Variant} /std/Bool/True/qed(),
            2,
            (y: #NatType) => #{node = Variant} /std/Bool/True/qed())"#,
        of,
        claimed
    )
}

/// A block under an arm where `n` is not `0`, whose fact about `f(a, q)` answers `f(a, claimed + 0 * z)`, another spelling of the number in the proof's place, where `claimed` is `q`.
fn past_a_number(claimed: &str) -> String {
    fill!(
        r#"
        let counted: (f: /F(n), a: #NatType, q: #NatType, z: #NatType) -> #NatType =
            (f: /F(n), a: #NatType, q: #NatType, z: #NatType) =>
                #{goal = #NatType} match f(a, q)
                | false => 1
                | true => let held: /std/Bool/Holds(f(a, #NatAdd(${claimed}, #NatMul(0, z)))) = #{node = Variant} /std/Bool/True/qed(); 0
                end;
        counted((x: #NatType, p: #NatType) => true, 1, 1, 2)"#,
        claimed
    )
}

/// What the certifier says of `/probe`, whose body is `body`, over the fixtures' types and the variables it matches on.
fn typed_by_a_variable(body: &str) -> Vec<Refusal> {
    core_text_refusals(&fill!(
        r#"
        ${PROPOSITIONS}
        ${TYPED_BY_A_VARIABLE}
        let /probe : (n: #NatType, m: #NatType, u: (x: #NatType) -> #BoolType, t: (x: #NatType) -> #{node = InductType} /Tag()(n), c: #NatType) -> #NatType =
            (n: #NatType, m: #NatType, u: (x: #NatType) -> #BoolType, t: (x: #NatType) -> #{node = InductType} /Tag()(n), c: #NatType) =>
                ${body};
        /std/Bool/True/qed()
        "#,
        PROPOSITIONS,
        TYPED_BY_A_VARIABLE,
        body
    ))
}

/// Whether `verdicts` refuse nothing but the term the text closes with, which is put at `False`.
fn accepted(verdicts: &[Refusal]) -> bool {
    matches!(verdicts, [Refusal { name: None, .. }])
}

/// Whether `verdicts` refuse `/probe` for a proof at another type.
fn refused_at_a_claim(verdicts: &[Refusal]) -> bool {
    refuses(verdicts, Some("probe"), |error| {
        matches!(error, Error::Mismatch { .. })
    })
}

/// A fact answers a form whose proof's place only an arm's variable shows to be one: under `n` at `0`, a local bound at `F(n)` takes a proof second, so another proof there leaves the form the fact's. So it does under an arm on an unrelated expression around the case, and where one arm on an expression of `Tag(n)` solves `n` itself. The elaborator's `curios` `tests::matching::refinement` holds this proposition under this name.
///
/// Mutation-checked: with the certifier's filter taking no part of a form for a proof, the program with no arm around it is refused.
#[test]
fn a_fact_answers_past_a_proof_typed_by_a_variable_an_arm_refines() {
    for (opens, closes) in [
        ("#{goal = #NatType} match n | 0 => ", " | k + 1 => 2 end"),
        (
            "#{goal = #NatType} match u(c) | false => 3 | true => #{goal = #NatType} match n | 0 => ",
            " | k + 1 => 2 end end",
        ),
        (
            "#{goal = #NatType, cases = {family = /Tag}} match t(c) | zero() => ",
            " | succ(k) => 2 end",
        ),
    ] {
        let verdicts = |claimed: &str| {
            let block = past_a_proof("n", claimed);
            typed_by_a_variable(&fill!("${opens}${block}${closes}", opens, block, closes))
        };

        let held = verdicts("a");
        assert!(accepted(&held), "{opens}: {held:?}");
        let refused = verdicts("z");
        assert!(refused_at_a_claim(&refused), "{opens}: {refused:?}");
    }
}

/// Hold the module `verdicts` judges to its claims, each given as it holds and as it does not: it is accepted where every claim holds, and refused where one alone does not.
fn judged_claim_by_claim(claims: &[(&str, &str)], verdicts: impl Fn(&[&str]) -> Vec<Refusal>) {
    let held = claims.iter().map(|(held, _)| *held).collect::<Vec<_>>();
    let holds = verdicts(&held);
    assert!(accepted(&holds), "{holds:?}");

    for (at, (_, refuted)) in claims.iter().enumerate() {
        let mut claimed = held.clone();
        claimed[at] = refuted;
        let refused = verdicts(&claimed);
        assert!(refused_at_a_claim(&refused), "claim {at}: {refused:?}");
    }
}

/// A fact is read by the variables its own arm refines, whatever the filter read in another: in sibling arms where `F(n)`'s second argument is a proof in one and a number in the other, and before, inside and after an arm on `n` within one on `m`. Each claim is refused where it alone is false. Core lists a natural's cases in one order, so the siblings stand in that one. The elaborator's `curios` `tests::matching::refinement` holds this proposition under this name.
///
/// Mutation-checked: with the certifier's filter taking no part of a form for a proof, the first program is refused.
#[test]
fn a_fact_is_read_by_the_variables_its_own_arm_refines() {
    // Each claim as it holds and as it does not.
    let (proof, number) = (("a", "z"), ("q", "#NatAdd(q, 1)"));
    let under_a_guard = |body: String| {
        typed_by_a_variable(&fill!(
            "#{goal = #NatType} match u(c) | false => 3 | true => ${body} end",
            body
        ))
    };
    let siblings = |proved: &str, counted: &str| {
        let (proved, counted) = (past_a_proof("n", proved), past_a_number(counted));
        fill!(
            "#{goal = #NatType} match n | 0 => ${proved} | k + 1 => ${counted} end",
            proved,
            counted
        )
    };

    let two_arms = |claims: &[&str]| under_a_guard(siblings(claims[0], claims[1]));
    let around_an_arm = |claims: &[&str]| {
        let (before, after) = (past_a_proof("m", claims[0]), past_a_proof("m", claims[3]));
        let inside = siblings(claims[1], claims[2]);
        under_a_guard(fill!(
            r#"
            #{goal = #NatType} match m
            | 0 =>
                let before: (w: #NatType) -> #NatType = (w: #NatType) => ${before};
                let inside: (w: #NatType) -> #NatType = (w: #NatType) => ${inside};
                let after: (w: #NatType) -> #NatType = (w: #NatType) => ${after};
                #NatAdd(#NatAdd(before(0), inside(0)), after(0))
            | k + 1 => 2
            end"#,
            before,
            inside,
            after
        ))
    };

    judged_claim_by_claim(&[proof, number], two_arms);
    judged_claim_by_claim(&[proof, proof, number, proof], around_an_arm);
}
