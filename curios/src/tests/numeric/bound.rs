//! Discharging a bound: by a guard, by evaluation, or not at all.

use {crate::test_support::*, curios_common::fill, curios_core::DEFAULT_BUDGET};

// The control half of a minimal pair over the unfolding rule. `f`'s base arm returns a literal, so `f(0, n)` reduces to an `Intrinsic`-headed term, `force_rec` keeps that reduct, and the decided bound discharges by reduction. Identical in every other respect to the half below, which differs only in what the base arm returns.
#[test]
fn a_bound_over_a_recursion_returning_a_literal_discharges() {
    assert_eq!(
        run(r#"
        use /std/{Str, Nat}
        use /std/Bool/{Holds}
        def f(k : Nat, n : Nat) -> Nat =>
            match k | 0 => 5 | j + 1 => f(j, n) end;
        def bound(n : Nat) -> Holds(5 <= f(0, n)) => Nat/le/refl(5);
        /std/print("ok")
        "#),
        b"ok"
    );
}

// The other half: the same shape with a base arm returning a *parameter*. `f(0, n)` reduces correctly to `n`, and `force_rec` keeps that `Var`-headed reduct because it is free of the group: a head-shape test alone cannot tell a stuck form from an answer that happens to be a variable, and would leave the bound standing as `Holds(n <= f(0, n))`. Returning one's own parameter is the ordinary shape of an accumulator, which is why this is easy to hit.
#[test]
fn a_bound_over_a_recursion_returning_a_parameter_discharges() {
    assert_eq!(
        run(r#"
        use /std/{Str, Nat}
        use /std/Bool/{Holds}
        def f(k : Nat, n : Nat) -> Nat =>
            match k | 0 => n | j + 1 => f(j, n) end;
        def bound(n : Nat) -> Holds(n <= f(0, n)) => Nat/le/refl(n);
        /std/print("ok")
        "#),
        b"ok"
    );
}

// **A window's bound is stated over a sum, and a guard still discharges it.** `Bytes/slice(b, s, l)` demands `s + l <= len(b)`, so the proposition a guard has to meet contains an addition that folds away — `0 + 10` to `10`, `1 + k` to `k + 1` — and the fold happens inside the intrinsic reduction, one step *after* the refinement store is probed. Keying a probe on the operands as written would therefore miss every window bound, since a window is `(start, length)`; the store is asked again after the fold, and at the stuck reduct with an intrinsic's operands reduced, for exactly this reason, and these are the shapes that say so.
//
// `over_a_definition` is the shape that needs the *key* reduced rather than merely rewritten: the base is a local definition, so the probe unfolds it to the literal and cancels the shared floor while the registered key holds neither. The entry's reduced spelling settles that, under a ceiling and once per entry. `indexed` is the same story for `Bytes/get`'s strict bound.
//
// The control is the last: a guard establishing a *different* window must not discharge this one, or the probe would be collapsing comparisons rather than spellings of one.
#[test]
fn a_guard_discharges_a_window_bound_stated_over_a_sum() {
    assert_eq!(
        run(r#"
        use /std/{Str, Bytes, Nat}
        def head(b : Bytes) -> Bytes =>
            match 10 <= Bytes/length(b) | true => Bytes/slice(b, 0, 10) | false => 0x[] end;
        def interior(b : Bytes, k : Nat) -> Bytes =>
            match 1 + k <= Bytes/length(b) | true => Bytes/slice(b, 1, k) | false => 0x[] end;
        let named = 0x[0x61, 0x62, 0x63];
        let over_a_definition(k : Nat) -> Bytes =>
            match 1 + k <= Bytes/length(named)
            | true => Bytes/slice(named, 1, k)
            | false => 0x[]
            end;
        let indexed(b : Bytes, i : Nat) -> Bytes =>
            match i < Bytes/length(b) | true => 0x[Bytes/get(b, i)] | false => 0x[] end;
        /std/print("ok")
        "#),
        b"ok"
    );

    let error = typecheck(
        r#"
        use /std/{Str, Bytes, Nat}
        def mismatched(b : Bytes, k : Nat) -> Bytes =>
            match 1 + k <= Bytes/length(b) | true => Bytes/slice(b, 2, k) | false => 0x[] end;
        /std/print("unreachable")
        "#,
    )
    .expect_err("a guard over one window does not discharge another");

    assert!(
        error.contains("was not discharged"),
        "expected an undischarged window bound, got: {error}"
    );
}

// The guard records `n + n <= Bytes/length(b)` as written; the slice asks for `2 * n <= Bytes/length(b)`. The fold merges both to `2 · n` the moment they are built, so the refinement key matches; this pins that a sum keeps merging eagerly while a product of two sums does not.
#[test]
fn a_guard_over_like_terms_discharges_a_bound_spelled_the_other_way() {
    assert_eq!(
        run(r#"
        use /std/{Str, Bytes, Nat}
        def doubled(b : Bytes, n : Nat) -> Bytes =>
            match n + n <= Bytes/length(b) | true => Bytes/slice(b, 0, 2 * n) | false => 0x[] end;
        /std/print("ok")
        "#),
        b"ok"
    );
}

// A shape from `/std/Str`'s byte folds: `len(h :: t) - 1` is a difference over a folded recursive application, and `len(t)` is that recursion one step further. Both checkers judge the `refl`.
#[test]
fn a_difference_over_a_folded_recursion_converts_with_its_unfolding() {
    assert_eq!(
        run(r#"
        use /std/{Str, Bytes, Byte, Nat, Eq}
        def len(b : Bytes) -> Nat => match b | 0x[] => 0 | 0x[_, ..t] => 1 + len(t) end;
        def step(h : Byte, t : Bytes) -> Eq()(Nat/sub(len(0x[h, ..t]), 1), len(t)) => Eq/refl();
        /std/print("ok")
        "#),
        b"ok"
    );
}

// A bound whose subject does not descend is one the facts do not imply, and is reported so rather than as exhaustion: no checker unfolds such a subject, so the bound is decided by none, whether or not the subject would return at its input, and a guard on it would discharge it. `spin` recurses on `p + 1`, which no size-change order accepts.
//
// The budget is stated rather than defaulted so that a checker unfolding `spin` again spends it in well under a second, where the default would buy nothing but the wait.
#[test]
fn a_bound_over_a_diverging_subject_is_refused_as_undischarged() {
    let error = typecheck_within(
        100_000,
        r#"
        use /std/{Nat, Int}
        def spin(n : Nat) -> Int => match n | 0 => +0 | p + 1 => spin(p + 1) end;
        def k : Nat = Int/to_nat(spin(3));
        /std/print("unreachable")
        "#,
    )
    .expect_err("a diverging subject cannot discharge a bound");

    assert!(
        error.contains("undischarged bound") && error.contains("spin(3)"),
        "expected the undischarged bound, got: {error}"
    );
    assert!(
        !error.contains("budget spent"),
        "no checker unfolds the subject, got: {error}"
    );
}

// `Int/NonNeg` says `Int/ge(a, 0)`; the guard says `0 <= a`. Unmirrored, they would be two neutrals neither conversion nor refinement relates; the `/sys` rows build both as `Int/le(0, a)`, and the reducer mirrors one built by hand.
#[test]
fn a_guard_spelled_the_other_way_discharges_a_bound() {
    assert_eq!(
        run(r#"
        use /std/{Str, Nat, Int}
        def narrow(a : Int) -> Nat => match 0 <= a | true => Int/to_nat(a) | false => 0 end;
        /std/print(Nat/to_str(narrow(+7)))
        "#),
        b"7"
    );
}

// A bound whose subject is a *computed* value is discharged by evaluating that value, at elaboration time. `Bytes/slice` states `10 <= Bytes/length(b)`, so `Bytes/slice(built, 0, 10)` puts `go(100000, 0x[])` in a type and the compiler runs the loop. A hundred thousand iterations cost far more than the half-million budget these fixtures run at, though within the default, so the refusal below is the budget doing exactly its job, and the small figure stated here only makes the fixture cheap.
//
// **The refusal is a bounded computation exceeding its allowance, not the machine running out.** The budget prices what a reduction builds, and `curios-core`'s `FUSION_CAP` keeps an all-literal concatenation from recopying its whole accumulator every step, so the volume of construction stays linear in the iteration count; `curios`'s `tests::reduction` holds the figures.
//
// The trio below is what isolates the cause. All three build the same value; they differ in whether the bound's subject is that value or a parameter standing for it, and in how much of it there is.
#[test]
fn a_bound_on_a_computed_subject_evaluates_it() {
    let error = typecheck_within(
        500_000,
        r#"
        use /std/{Bytes, Nat, Str}
        def go(i : Nat, acc : Bytes) -> Bytes =>
            match i | 0 => acc | k + 1 => go(k, 0x[..acc, ..Str/to_bytes("0123456789")]) end;
        let built = go(100000, 0x[]);
        let head = Bytes/slice(built, 0, 10);
        /std/print("unreachable")
        "#,
    )
    .expect_err("the bound's subject is evaluated, and cannot finish inside this budget");

    assert!(
        error.contains("budget spent"),
        "expected a spent-budget refusal, got: {error}"
    );
}

// A bound over a local is put to the guards over that local, and a matched value that names it is computed for that: where the budget ends there, what is told is the value and that the bound may stand ahead of its match, where the bound itself is quick. Written so it is accepted, and a budget spent under no match is told with no word of one.
#[test]
fn a_bound_the_budget_ends_names_the_matched_value_that_spent_it() {
    let within = |body: &str| {
        typecheck_within(
            1_000_000,
            &fill!(
                r#"
                use /std/{Nat, Eq}
                def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
                ${body}
                /std/print("ok")
                "#,
                body
            ),
        )
    };
    let named = "│  `slow(100000000) + x`, matched around it, was still being computed\n│  move what does not need that match above it\n";

    let refused = within(
        r#"
        def f(x: Nat) -> Nat =>
            let a = slow(100000000) + x;
            match a | 0 => 0 | _ + 1 => match 0 < x | true => 10 / x | false => 0 end end;
        "#,
    )
    .expect_err("the bound asks what `a` comes to");
    assert!(
        refused.contains("budget spent") && refused.contains(named),
        "{refused}"
    );

    within(
        r#"
        def f(x: Nat) -> Nat =>
            let a = slow(100000000) + x;
            let r = match 0 < x | true => 10 / x | false => 0 end;
            match a | 0 => 0 | _ + 1 => r end;
        "#,
    )
    .expect("ahead of the match nothing asks what `a` comes to");

    let alone = within("def told: Eq()(slow(100000000), 0) = Eq/refl();")
        .expect_err("the side is longer than the budget");
    assert!(
        alone.contains("budget spent") && !alone.contains("matched around it"),
        "{alone}"
    );
}

// **The obvious spelling, at a size the ordinary budget admits.** No helper stands between the bound and its computed subject — the compiler runs the loop, measures what it built, and discharges `10 <= Bytes/length(built)` from the result. This is what a user reaching for `Bytes/slice` on a computed value writes, and what decides whether it works is the ordinary reduction budget, on a cost linear in the iteration count, rather than how much memory the host happens to have.
#[test]
fn a_bound_on_a_small_computed_subject_discharges() {
    typecheck_within(
        DEFAULT_BUDGET,
        r#"
        use /std/{Bytes, Nat, Str}
        def go(i : Nat, acc : Bytes) -> Bytes =>
            match i | 0 => acc | k + 1 => go(k, 0x[..acc, ..Str/to_bytes("0123456789")]) end;
        let built = go(2000, 0x[]);
        let head = Bytes/slice(built, 0, 10);
        /std/print("ok")
        "#,
    )
    .expect("a computed subject the budget can afford discharges its own bound");
}

// The shared figure above and below is *priced reduction work*, not transitions. What the pair asserts is the contrast — the computed spelling is refused and the opaque one is ample, at one budget.
//
// The control: the same program with the bound read off a parameter. `b` is opaque behind `head_of`, the guard refines it once and generically, and nothing computes — so the identical budget that the hundred-thousand-iteration spelling cannot finish inside is ample here. It says that opacity costs *nothing*, not that opacity is how a computed subject survives.
#[test]
fn a_bound_behind_a_parameter_evaluates_nothing() {
    typecheck_within(
        500_000,
        r#"
        use /std/{Bytes, Nat, Str}
        def go(i : Nat, acc : Bytes) -> Bytes =>
            match i | 0 => acc | k + 1 => go(k, 0x[..acc, ..Str/to_bytes("0123456789")]) end;
        def head_of(b : Bytes) -> Bytes =>
            match 10 <= Bytes/length(b) | true => Bytes/slice(b, 0, 10) | false => 0x[] end;
        let built = go(100000, 0x[]);
        let head = head_of(built);
        /std/print("ok")
        "#,
    )
    .expect("a bound over an opaque parameter reduces nothing");
}

/// **The two narrowings out of `Flt` state their domains, and a guard discharges them.** `Flt/to_nat` demands `/std/Flt/NonNeg` and `Flt/to_int` demands `/std/Flt/Finite`, both decided over the raw comparisons — so refining the scrutinee is what makes the obligation reduce to `True`, exactly as `Int/to_nat`'s bound does.
///
/// The `try_` forms are the same discharge routed through `/std/Flt`'s deciders, which is the shape a caller who cannot guard in place reaches for. A closed literal is deliberately *not* probed here: it needs the fold, which the fixture below holds, and this one is what says the bounds stand without it.
#[test]
fn a_flt_narrowing_bound_discharges_behind_a_guard() {
    assert_eq!(
        run(r#"
        use /std/{Flt, Nat, Int, Str, Option}
        def to_nat_or(f: Flt, fallback: Nat) -> Nat =>
            match Flt/ge(f, +0.0) && Flt/lt(f, +inf.0)
            | true => Flt/to_nat(f)
            | false => fallback
            end;
        def to_int_or(f: Flt, fallback: Int) -> Int =>
            match Flt/lt(-inf.0, f) && Flt/lt(f, +inf.0)
            | true => Flt/to_int(f)
            | false => fallback
            end;
        /std/print(Str/concat(
            Str/concat(Nat/to_str(to_nat_or(2.5, 9)), " "),
            Int/to_str(to_int_or(-2.5, +9))))
        "#),
        b"2 -2"
    );
}

/// The bounds refuse what they exclude, at runtime through the deciding pair: a NaN and either infinity are not numbers, and a negative is not a non-negative one. `-0.0` *is* non-negative, because IEEE says `-0.0 >= +0.0`, and that is the case a reader is most likely to think the bound rejects.
///
/// Both deciders appear, because they state different domains: `non_neg` excludes a negative where `finite` admits it, and each excludes both infinities and the NaN. Reading them side by side is what shows `-2.5` is the one column they disagree on.
#[test]
fn a_flt_narrowing_bound_refuses_what_is_not_a_number() {
    assert_eq!(
        run(r#"
        use /std/{Flt, Nat, Int, Str, Option, List}
        def to_nat(f: Flt) -> Str =>
            match Flt/try_to_nat(f) | some(n) => Nat/to_str(n) | none() => "-" end;
        def to_int(f: Flt) -> Str =>
            match Flt/try_to_int(f) | some(n) => Int/to_str(n) | none() => "-" end;
        def probe(f: Flt) -> Str => Str/concat(Str/concat(to_nat(f), "/"), to_int(f));
        /std/print(List/fold(
            [probe(2.5), probe(-0.0), probe(-2.5), probe(+inf.0), probe(-inf.0),
                probe(+nan.0)],
            "",
            (s, acc) => Str/concat(acc, Str/concat(s, " "))))
        "#),
        b"2/+2 0/+0 -/-2 -/- -/- -/- "
    );
}

/// **The call the fold buys.** With `Flt` operations folding through the model, a closed narrowing discharges its own bound: `NonNeg(2.5)` reduces to `True` because the comparisons in it reduce, so nothing is written at the call site. That is exactly the one shape a guard cannot stand in for.
///
/// The `refl` laws beside it are the same fold read as an equation, and each holds *here* rather than being a property of whatever machine compiled the program.
///
/// `0.1 + 0.2 == 0.3` is the row worth reading twice. It is **false** in binary64 and true in binary32, so at this format the famous example is ours — and this fixture is where the difference is pinned rather than assumed: a claim about floats is something the compiler checks rather than something a comment asserts.
#[test]
fn a_closed_flt_bound_discharges_and_the_model_decides_the_laws() {
    assert_eq!(
        run(r#"
        use /std/{Flt, Nat, Int, Str, Eq, Bool}
        def two: Nat = Flt/to_nat(2.5);
        def minus_two: Int = Flt/to_int(-2.5);
        def sum: Eq()(Flt/add(1.0, 1.0), 2.0) = Eq/refl();
        def binary64_is_not_binary32: Eq()(Flt/eql(Flt/add(0.1, 0.2), 0.3), false) = Eq/refl();
        def tie: Eq()(Flt/nearest(2.5), 2.0) = Eq/refl();
        def subnormal_tie: Eq()(Flt/div(5.0e-324, 2.0), +0.0) = Eq/refl();
        def signed_zero: Eq()(Flt/add(-0.0, +0.0), +0.0) = Eq/refl();
        def round_trip: Eq()(Flt/of_le_bytes(Flt/to_le_bytes(2.5)), 2.5) = Eq/refl();
        def widen: Eq()(Flt/to_nat(Flt/of_nat(16777215)), 16777215) = Eq/refl();
        /std/print(Str/concat(Nat/to_str(two), Int/to_str(minus_two)))
        "#),
        b"2-2"
    );
}

// `Nat/descend` over the identity measure is course-of-values induction at a family of propositions and the same recursion at one of data: `below` proves `Lt(n, n + 3)` through the first and the proof discharges `List/get`'s bound, an erased position. The second computes: a step that reads the hypothesis two steps down is a recursion the successor's principle cannot express, and `recurse` carries it on a bound the measure fits under.
#[test]
fn recursion_on_a_bound_serves_a_proposition_and_a_computation() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Str, Char, List, prove}
        use /std/Bool/{Holds}
        def below(n: Nat) -> Holds(n < n + 3) =>
            Nat/descend((k: Nat) => k, (k) => Holds(k < k + 3), (k, _) => prove(), n);
        def fib(n: Nat) -> Nat =>
            Nat/descend(
                (k: Nat) => k,
                (k) => Nat,
                (k, ih) =>
                    match k
                    | 0 => 0
                    | kp + 1 =>
                        match kp
                        | 0 => 1
                        | kpp + 1 => ih(kp, prove()) + ih(kpp, prove())
                        end
                    end,
                n);
        /std/print(Str/flatten([
            Str/of_char(List/get(@Char, ['h', 'e', 'l', 'l', 'o'], 2, @below(2))),
            Nat/to_str(fib(1)),
            ",",
            Nat/to_str(fib(10))]))
        "#),
        b"l1,55"
    );
}

// A refused bound names what nothing discharged, not only the slot it would have filled. The binder says *where* the refusal is; the proposition says what was asked for, which is the whole of why the call was refused — and for a decided proposition keyed by a written name, `Has(layout, "sidebr")` and its kind, the binder alone reports something a reader cannot act on. The birth record carries the binder's instantiated type, and the implicit branch renders its bound as the witness branch beside it renders its goal.
#[test]
fn an_undischarged_bound_is_named_in_the_refusal() {
    let error = typecheck(
        r#"
        use /std/{Str, Bytes, Nat, Bool}
        def unguarded(b : Bytes, k : Nat) -> Bytes =>
            Bytes/slice(b, 2, k);
        /std/print("unreachable")
        "#,
    )
    .expect_err("nothing discharges the window bound");

    assert!(
        error.contains("nothing discharged `Bool/Holds(2 + k <= Bytes/length(b))`"),
        "expected the refusal to name the bound, got: {error}"
    );
}

// A fact read off a structure update's base is spelled through the base as its author wrote it. The update binds its base to a local of its own, which has no name for a report to print, and what the base and that local state alike is listed once.
#[test]
fn a_fact_of_an_updates_base_is_spelled_through_the_base() {
    let error = typecheck(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        struct Positive: pub Type { n: Nat, @ok: Holds(0 < n) }
        def zeroed(p: Positive) -> Positive => Positive { ..p, n = 0 };
        /std/print("unreachable")
        "#,
    )
    .expect_err("zero is not above zero");

    assert_eq!(error.matches("`p.ok`: `0 < p.n`").count(), 1, "{error}");
    assert!(!error.contains("x.ok"), "{error}");
}

// A bound over a length reached by two routes is proved. `Str/of_char(c).bytes` unfolds to `Char/to_utf8(c)`, whose body binds its code point with a `let`. The reducer substitutes a `let` as the certifier does, so both unfoldings spell one term; bound as a fresh definition per unfolding, the two lengths would come back spelled with differently named `code`s, the prover would read them as two atoms, and `k + w <= k + w + 1` would be refused although conversion identifies the two.
#[test]
fn a_bound_over_one_length_reached_by_two_routes_discharges() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Bytes, Char, Str, prove}
        use /std/Bool/{Holds}
        def _within(c: Char, k: Nat)
            -> Holds(k + Bytes/length(Char/to_utf8(c)) <= k + Bytes/length(Str/of_char(c).bytes) + 1) =>
            prove();
        /std/print("ok")
        "#),
        b"ok"
    );
}

// **A bound stated by a concept's member discharges where the module declares the row.** `Rem`'s `Ok` is a member, so the slot `Rem/rem` leaves for it is `Ok` projected out of the `Rem(Num)` row, and the bound reduces only through that row — one this module declares, which nothing `probe` writes names. The order is therefore the lowering's to find, from the wrapper `probe` references: `Rem/rem` belongs to a concept `/std` declared, so the edge is read off `/std`'s module rather than off an item here. The `Ord(Num)` row is what makes the order matter, since its methods are this module's definitions and no row can simply lead the unit.
#[test]
fn a_member_bound_discharges_through_a_row_the_module_declares() {
    assert_eq!(
        run(r#"
        use /std/{Str, Nat, Bool, Eq, Ordering}
        use /std/Bool/{Holds}
        use /std/ops/{Cmp, Eql, Rem, Ord}
        struct Num: Type { n : Nat }
        def ord(a : Num, b : Num) -> Ordering => Nat/ord(a.n, b.n);
        def lt(a : Num, b : Num) -> Bool => a.n < b.n;
        def le(a : Num, b : Num) -> Bool => a.n <= b.n;
        satisfy Eql(Num) { .. }
        satisfy Eql/Lawful(Num) { .. }
        def one(n : Nat, m : Nat, e : Eq()(n, m)) -> Eq()(Num { n = n }, Num { n = m }) =>
            let refl() = e;
            Eq/refl();
        satisfy Cmp(Num) { lt = lt, le = le }
        satisfy Ord(Num) {
            ord = ord,
        }
        satisfy Ord/Lawful(Num) {
            flips(a, b) => Ord/Lawful/flips(a.n, b.n),
            trans(a, b, c, p, q) => Ord/Lawful/trans(a.n, b.n, c.n, p, q),
            eq(a, b, h) => one(a.n, b.n, Ord/Lawful/eq(a.n, b.n, h)),
            is_lt(a, b) => Ord/Lawful/is_lt(a.n, b.n),
            is_le(a, b) => Ord/Lawful/is_le(a.n, b.n),
        }
        satisfy Rem(Num) { Ok(b) => Holds(0 < b.n), rem(a, b, @ok) => a }
        def probe() -> Num => Rem/rem(Num { n = 10 }, Num { n = 3 });
        /std/print("ok")
        "#),
        b"ok"
    );
}

// The procedure's facts are over a carrier's own operations, so a law it cites is a declaration of the carrier, stated over those operations: a dictionary a premise brings into scope at `Nat` or at `Int` is another's, and answers for nothing of a citation, at the carrier of the bound or at `Int`, where every sum is closed.
#[test]
fn a_bound_under_a_dictionary_premise_is_proved_by_the_carriers_own_laws() {
    let source = r#"
        use /std/{Nat, Int, prove, print}
        use /std/Bool/{Holds}
        use /std/ops/{Add, Cmp, Eql}
        pub def below(use Add(Nat), i: Nat, n: Nat, p: Holds(i < n)) -> Holds(i <= n) =>
            prove();
        pub def chained(
            use Eql(Nat),
            use Cmp(Nat),
            i: Nat,
            n: Nat,
            m: Nat,
            p: Holds(Nat/le(i, n)),
            q: Holds(Nat/le(n, m)),
        ) -> Holds(Nat/le(i, m)) =>
            prove();
        pub def widened(use Add(Int), i: Nat, n: Nat, p: Holds(Nat/lt(i, n))) -> Holds(Nat/le(i, n)) =>
            prove();
        print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}
