//! What a program that grows costs to answer.
//!
//! A runaway is a short program whose one claim makes a checker do more the longer it is let run: a recursion that takes a step a unit, a pair of calls whose unfolding meets the pair again, a sum that gains a summand or a product a factor at every step, a type that nests a constructor at every step. None is refused for what it is written as. Each is answered by a verdict where a rule decides it, inside a budget its fixture states, and ended by its budget where none does; what a unit of that budget buys is the half of `documentation/design/soundness/a-reduction-step-costs-what-it-builds.md`'s premise a count of units cannot show.
//!
//! A runaway that answers inside a stated budget is a fixture here, and so is a proof a rule keeps inside one, stated whole; the bench's `runaway_measurements` (`xbench/src/measurements/runaways.rs`) counts what every runaway costs at a budget and at twice it.
//!
//! What a budget may never do is decide: the two fixtures at the end are a program refused at every budget, where a clash concluded from an unfinished computation would have excused an arm at an equation a lemma inhabits, and a pair of programs with one edge, where a memo crossing a declaration boundary would have let a neighbour pay for a fold. Both are stated at budgets rather than at sizes, so they read what exhaustion is allowed to conclude rather than what a unit buys.

use {crate::test_support::*, curios_common::fill};

/// What `shape` is refused for under `budget`.
fn refused(budget: u64, shape: Runaway) -> String {
    typecheck_within(budget, &runaway(shape)).expect_err("the runaway's claim is not accepted")
}

/// A recursion at a literal no budget reaches is ended by its budget, and says so.
#[test]
fn a_recursion_no_budget_reaches_is_ended_by_its_budget() {
    let report = refused(25_000, Runaway::Spin);

    assert!(report.contains("budget spent"), "{report}");
}

/// `held`, which hands a proof about `spin` at `p` back as one about it at `q`, `p` and `q` two values of a `T` declared at `${sort}`: a call a hundred billion steps from its answer.
const TWO_CALLS_NO_BUDGET_RUNS: &str = r#"
    use /std/{Eq, Io, Nat}

    induct T: pub ${sort} | t() end

    def spin(n: Nat, p: T) -> Nat => match n | 0 => 0 | k + 1 => spin(k, p) end;

    pub def held(
        p: T,
        q: T,
        x: Eq()(spin(100000000000, p), 0),
    ) -> Eq()(spin(100000000000, q), 0) =>
        x;

    Io/pure(())
    "#;

/// Two calls no budget runs to their end are one where their arguments are, and both checkers say so inside a small budget: they differ in a proof, so the spines decide them and neither is run. The control is the same program over a `T` whose two values are two: the arguments are apart, so the calls are run, until the budget is spent.
#[test]
fn two_calls_no_budget_runs_are_one_by_their_arguments() {
    assert_eq!(
        typecheck_within(25_000, &fill!(TWO_CALLS_NO_BUDGET_RUNS, sort = "Prop")),
        Ok(())
    );

    let report = typecheck_within(25_000, &fill!(TWO_CALLS_NO_BUDGET_RUNS, sort = "Type"))
        .expect_err("two calls apart in a value are not one");
    assert!(report.contains("budget spent"), "{report}");
}

/// A match whose value is at a call of the definition it stands in is typed at that call as it is written, and what the call computes to, whose own body holds the match again, is typed by nothing: at a value of a record, at a function, at a function into types, whose level is all that is asked of it, and at a value built out of calls. A payload so solved is no smaller for it.
#[test]
fn a_match_at_a_call_of_its_own_definition_is_typed_inside_a_small_budget() {
    let program = |declarations: &str, shown: &str| {
        format!("use /std/{{Nat}}\n{declarations}\n/std/print(Nat/to_str({shown}))")
    };
    for (declarations, shown, answer) in [
        (
            "struct R: Type { a: Nat }
            induct Held: (R) -> Type | held(k: R): (k) end
            def g(n: Nat) -> R =>
                R { a = match n | 0 => 0 | m + 1 => match Held/held(g(m)) | held(k) => k.a + 1 end end };",
            "g(3).a",
            "3",
        ),
        (
            "struct R: Type { a: Nat }
            induct View: (R) -> Type | view(k: Nat): (R { a = k }) end
            def see(r: R) -> View(r) => View/view(r.a);
            def g(n: Nat) -> R =>
                R { a = match n | 0 => 0 | m + 1 => match see(g(m)) | view(k) => k + 1 end end };",
            "g(3).a",
            "3",
        ),
        (
            "induct Same: ((Nat) -> Nat) -> Type | same(k: (Nat) -> Nat): (k) end
            def f(n: Nat) -> (Nat) -> Nat =>
                (x) => match n | 0 => x | m + 1 => match Same/same(f(m)) | same(k) => k(x) end end;",
            "f(3)(4)",
            "4",
        ),
        (
            "induct Same: ((Nat) -> Type) -> Type | same(k: (Nat) -> Type): (k) end
            def f(n: Nat) -> (Nat) -> Type =>
                (x) => match n | 0 => Nat | m + 1 => match Same/same(f(m)) | same(k) => k(x) end end;
            def at(x: f(2)(0)) -> Nat => x;",
            "at(5)",
            "5",
        ),
        (
            "induct Code: Type | nil() | cons(x: (Nat) -> Nat, r: Code) end
            induct Held: (Code) -> Type | held(c: Code): (c) end
            def D(m: Nat) -> Code =>
                match m
                | 0 => Code/nil()
                | k + 1 =>
                    Code/cons(
                        (n) => match k | 0 => n | _ + 1 => match Held/held(D(k)) | held(_) => n + 1 end end,
                        D(k))
                end;",
            "match D(3) | nil() => 0 | cons(x, _) => x(5) end",
            "6",
        ),
    ] {
        let source = program(declarations, shown);
        assert_eq!(typecheck_within(25_000, &source), Ok(()), "{shown}");
        assert_eq!(run(&source), answer.as_bytes(), "{shown}");
    }

    let refusal = typecheck_within(
        25_000,
        &program(
            "induct Of: (Nat) -> Type | of(n: Nat): (n) end
            pub def f(n: Nat) -> /std/Bool/False => match Of/of(n + 1) | of(m) => f(m) end;",
            "1",
        ),
    )
    .expect_err("a recursion at a larger number is not shown to end");
    assert!(!refusal.contains("budget spent"), "{refusal}");
}

/// A pair of calls whose unfolding meets the pair again is told apart and not left to its budget, whatever the calls build on the way: a sum one summand longer under a binder, a sum built apart from what they differ in, a sum of calls under no binder, and nothing at all.
#[test]
fn a_pair_of_calls_met_again_is_told_apart_inside_a_small_budget() {
    for shape in [
        Runaway::Sums,
        Runaway::SumsApart,
        Runaway::SumsOfCalls,
        Runaway::Halvings,
    ] {
        let report = refused(25_000, shape);

        assert!(report.contains("type mismatch"), "{report}");
    }
}

/// Two recursions of one shape, each of whose unfoldings is the other's one step on, are one, and both checkers hold them so inside a small budget.
#[test]
fn two_recursions_of_one_shape_are_one_inside_a_small_budget() {
    assert_eq!(typecheck_within(25_000, &runaway(Runaway::Rounds)), Ok(()));
}

/// A sum that gains a call at every step, whose atoms each fold classes again, is told apart from what it is claimed equal to inside half a million units.
#[test]
fn a_sum_classed_at_every_step_is_told_apart_inside_its_budget() {
    let report = refused(500_000, Runaway::Classes(62));

    assert!(report.contains("type mismatch"), "{report}");
}

/// A product that gains a factor at every step is told apart from what it is claimed equal to inside two million units: a square of its steps, where a fold charged by its monomials alone spent a multiple of them and built the square for nothing.
#[test]
fn a_product_that_gains_a_factor_a_step_is_told_apart_inside_its_budget() {
    let report = refused(2_000_000, Runaway::Powers(250));

    assert!(report.contains("type mismatch"), "{report}");
}

/// A power widened and compared at every step is reduced to its value inside two and a half million units, each step paying for the factors of one image and not for their square.
#[test]
fn a_power_widened_at_every_step_is_reduced_inside_its_budget() {
    let report = refused(2_500_000, Runaway::Images(250, 50));

    assert!(report.contains("type mismatch"), "{report}");
}

/// One term built by two recursions, the second opened alone a step at a time, is held one by both checkers inside six hundred thousand units. The certifier nests a comparison at every step it opens, and each is a level of its depth, which is most of what the claim costs.
#[test]
fn a_side_opened_alone_a_step_at_a_time_is_held_inside_its_budget() {
    assert_eq!(
        typecheck_within(600_000, &runaway(Runaway::Stacks(500))),
        Ok(())
    );
}

/// A recursion whose last step applies a variable is held two thousand steps deep inside three hundred thousand units, as the same recursion ending at its argument is: forcing it keeps the application it ends at, where keeping the call made conversion run what was left of the recursion again at every step it opened.
#[test]
fn a_recursion_that_ends_at_an_applied_variable_is_held_inside_its_budget() {
    assert_eq!(
        typecheck_within(300_000, &runaway(Runaway::Walks(2000))),
        Ok(())
    );
}

/// A sum denoted from its syntax is the sum it denotes at sixty leaves inside half a million units, in both checkers. The denotation's call met against the sum is a match on a variable, whose two arms each pose the rest, and the elaborator answers a comparison one of its runs decided as that run did, where deciding it again in each arm doubles with every leaf.
#[test]
fn a_sum_denoted_from_its_syntax_is_the_sum_inside_its_budget() {
    assert_eq!(
        typecheck_within(500_000, &runaway(Runaway::Denoted(60))),
        Ok(())
    );
}

/// A division in an arm that assumes its divisor nought stands as written, as one over a literal nought does, inside twenty-five thousand units in both checkers: the divisor fits the nought it divides, and a step taken there leaves that nought to be divided again.
#[test]
fn a_division_whose_divisor_an_arm_assumes_nought_takes_no_step() {
    let program = r#"
        use /std/{Nat, Eq, Io}
        use /std/Bool/{Holds}

        def _halves(
            d: Nat,
            @ok: Holds(d != 0),
        ) -> {quotient: Eq()(0 / d + 0, 0 / d), remainder: Eq()(0 % d + 0, 0 % d)} =>
            match d <= 0
            | true => (quotient = Eq/refl(), remainder = Eq/refl())
            | false => (quotient = Eq/refl(), remainder = Eq/refl())
            end;

        Io/pure(())
        "#;

    assert_eq!(typecheck_within(25_000, program), Ok(()));
}

/// A quotient of a trillion is taken by strides and not a unit at a time, inside fifty thousand units in both checkers, where its divisor is a literal and fits a dividend holding a literal beside what is none; and one whose divisor is known only by its bound stands.
#[test]
fn a_division_whose_quotient_is_large_is_taken_inside_a_small_budget() {
    let program = r#"
        use /std/{Nat, Eq, Io}
        use /std/Bool/{Holds}

        def _bounded(
            x: Nat,
        ) -> Eq()(
            1000000000000 / (255 - x + 1),
            1000000000000 / (255 - x + 1) + 0,
        ) =>
            Eq/refl();

        def _held(
            x: Nat,
        ) -> Eq()((7000000000000 + x) / 7, x / 7 + 1000000000000) =>
            Eq/refl();

        Io/pure(())
        "#;

    assert_eq!(typecheck_within(50_000, program), Ok(()));
}

/// A family holding a proof about what a library function computes of its payload, `Holds(_fits(s))` over `Str/to_lower`, is judged strictly positive inside twenty-five thousand units in both checkers: nothing the proof's type reaches names the family or one not yet judged, so the walk reads none of `to_lower`'s case tables.
#[test]
fn a_family_holding_a_proof_about_a_lowered_text_is_judged_inside_a_small_budget() {
    let program = r#"
        use /std/{Bool, Io, Str}
        use /std/Bool/{Holds}

        def _fits(s: Str) -> Bool => Bool/not(Str/contains(Str/to_lower(s), "</x"));

        induct _Fitted: Type
        | fitted(s: Str, @fits: Holds(_fits(s)))
        end

        Io/pure(())
        "#;

    assert_eq!(typecheck_within(25_000, program), Ok(()));
}

/// A chain of `length` definitions past the first, each answering a type by a recursion of its own and reaching the one before it in both its arms.
fn chained(length: usize) -> String {
    let links = (1..=length)
        .map(|link| {
            fill!(
                "def F${link}(X: Type, n: Nat) -> Type => match n | 0 => F${last}(X, n) | k + 1 => {F${last}(X, k), F${link}(X, k)} end;\n",
                link,
                last = link - 1,
            )
        })
        .collect::<String>();
    fill!(
        "def F0(X: Type, n: Nat) -> Type => match n | 0 => X | k + 1 => {Nat, F0(X, k)} end;\n${links}",
        links
    )
}

/// A family and a record over a type its recursions compute are judged inside a small budget in both checkers, each group met being climbed under the climbs around it and once a step: a definition whose body calls a recursion that leads back to it, which would climb each inside the other without end, inside twenty-five thousand units, and the last of a chain of six definitions inside a hundred thousand.
#[test]
fn a_declaration_over_recursions_that_reach_each_other_is_judged_inside_a_small_budget() {
    let led_back = "def Outer(X: Type, n: Nat) -> Type => match n | 0 => X | m + 1 => {Nat, Inner(X, m, m)} end;\ndef Inner(X: Type, m: Nat, k: Nat) -> Type => match k | 0 => Outer(X, m) | j + 1 => {Nat, Inner(X, m, j)} end;\n";

    for (budget, computed, type_) in [
        (25_000, led_back, "Outer(X, n)"),
        (100_000, chained(6).as_str(), "F6(X, n)"),
    ] {
        for held in [
            "induct _Held(X: Type): Type\n| mk(n: Nat, f: ${type_})\nend",
            "struct _Held(X: Type): Type { n: Nat, f: ${type_} }",
        ] {
            let held = fill!(held, type_);
            let program = fill!(
                "use /std/{Io, Nat}\n\n${computed}\n${held}\n\nIo/pure(())\n",
                computed,
                held,
            );

            assert_eq!(typecheck_within(budget, &program), Ok(()), "{held}");
        }
    }
}

/// A conjunction of two hundred and fifty-six bounds is read for what its conjuncts cost and no more: each `&&` hands its first operand on as it is written, which is not elaborated again at every `&&` after it.
#[test]
fn a_long_conjunction_is_read_inside_what_its_conjuncts_cost() {
    let names = (0..256).map(|n| format!("x{n}")).collect::<Vec<_>>();
    let parameters = names.iter().map(|name| format!("{name}: Nat, "));
    let bounds = names.iter().map(|name| format!("{name} < 9"));
    let program = fill!(
        r#"
        use /std/{Nat, Bool, Io, prove}
        use /std/Bool/{Holds}

        def first(${parameters}held: Holds(${bounds})) -> Holds(x0 < 10) => prove();

        Io/pure(())
        "#,
        parameters = parameters.collect::<String>(),
        bounds = bounds.collect::<Vec<_>>().join(" && ")
    );

    assert_eq!(typecheck_within(600_000, &program), Ok(()));
}

/// Facts whose first half takes long to compute are read inside the budget the longest of the declarations needs by itself: whether what opening a call left of a half stands is asked apart from the budget of the declaration that reads it, which may need none of them.
#[test]
fn facts_with_a_dear_half_take_nothing_from_who_reads_them() {
    let program = r#"
        use /std/{Nat, Bool, Io, prove}
        use /std/Bool/{Holds}

        def down(n: Nat, sum: Nat) -> Nat => match n | 0 => sum | k + 1 => down(k, sum + n) end;
        def one(x: Nat, s: Nat) -> Bool => (match down(3000, 0) | _ + 1 => x < 3 end) && s < 5;
        def two(x: Nat, s: Nat) -> Bool => (match down(3001, 0) | _ + 1 => x < 3 end) && s < 5;
        def three(x: Nat, s: Nat) -> Bool => (match down(3002, 0) | _ + 1 => x < 3 end) && s < 5;
        def read(
            x: Nat,
            s: Nat,
            p: Holds(one(x, s)),
            q: Holds(two(x, s)),
            r: Holds(three(x, s)),
            w: Holds(s < 7),
        ) -> Holds(s < 8) =>
            prove();

        Io/pure(())
        "#;

    assert_eq!(typecheck_within(600_000, program), Ok(()));
}

/// Two types nested alike five hundred deep and apart at their core are told apart inside a million units.
#[test]
fn two_types_nested_alike_are_told_apart_inside_their_budget() {
    let report = refused(1_000_000, Runaway::Nests(500));

    assert!(report.contains("type mismatch"), "{report}");
}

/// A proof whose guards meet an arm on an expression at every step: `/std`'s former `Int/DivMod/unique`, which splits an integer by its sign and bounds both splits through the elaborator's procedure, every bound a match on a comparison inside the arms of the ones before it.
const A_PROOF_WHOSE_GUARDS_EVERY_ARM_SETTLES_AGAIN: &str = r#"
    use /std/{Nat, Int, Eq, prove, Bool, Io}
    use /std/ops/{Eql}

    struct DivMod(n: Int, d: Nat): Type {
        quotient: Int,
        remainder: Nat,
        joined: Eq()(n, quotient * Int/of_nat(d) + Int/of_nat(remainder)),
        bounded: Bool/Holds(remainder < d),
    }

    def of(n: Int, d: Nat, @ok: Bool/Holds(d != 0)) -> DivMod(n, d) =>
        match Int/view(n)
        | nonneg(m) =>
            let split = Nat/DivMod/of(m, d);
            DivMod {
                quotient = Int/of_nat(m / d),
                remainder = m % d,
                joined =
                    Eql/Lawful/eq(
                        Int/of_nat(m),
                        Int/of_nat(m / d) * Int/of_nat(d) + Int/of_nat(m % d),
                        prove()),
                bounded = split.bounded }
        | neg(m) =>
            let _ = Nat/DivMod/of(m, d);
            DivMod {
                quotient = -1 - Int/of_nat(m / d),
                remainder = d - 1 - m % d,
                joined =
                    Eql/Lawful/eq(
                        -1 - Int/of_nat(m),
                        (-1 - Int/of_nat(m / d)) * Int/of_nat(d) + Int/of_nat(d - 1 - m % d),
                        prove()),
                bounded = prove() }
        end;

    def unique(
        n: Int,
        d: Nat,
        q: Int,
        r: Nat,
        @ok: Bool/Holds(d != 0),
        joined: Eq()(n, q * Int/of_nat(d) + Int/of_nat(r)),
        bounded: Bool/Holds(r < d),
    ) -> {quotient: Eq()(q, of(n, d).quotient), remainder: Eq()(r, of(n, d).remainder)} =>
        let split = of(n, d);
        let same: Bool/Holds(
            q * Int/of_nat(d) + Int/of_nat(r)
                == split.quotient * Int/of_nat(d) + Int/of_nat(split.remainder)) = prove();
        let quotient: Eq()(q, split.quotient) = Eql/Lawful/eq(q, split.quotient, prove());
        let rest: Bool/Holds(
            split.quotient * Int/of_nat(d) + Int/of_nat(r)
                == split.quotient * Int/of_nat(d) + Int/of_nat(split.remainder)) =
            Eq/subst(
                (x: Int) =>
                    Bool/Holds(
                        x * Int/of_nat(d) + Int/of_nat(r)
                            == split.quotient * Int/of_nat(d) + Int/of_nat(split.remainder)),
                quotient,
                same);
        (quotient = quotient, remainder = Eql/Lawful/eq(r, split.remainder, prove()));

    Io/pure(())
    "#;

/// A proof whose guards meet an arm on an expression at every step answers inside a million units, in both checkers: under each arm every guard in force is settled again from its own spelling, a walk of the term its key already reduced to, where settled again from its key each guard would unfold again at every arm inside it.
#[test]
fn a_proof_whose_guards_every_arm_settles_again_answers_inside_its_budget() {
    assert_eq!(
        typecheck_within(1_000_000, A_PROOF_WHOSE_GUARDS_EVERY_ARM_SETTLES_AGAIN),
        Ok(())
    );
}

/// A bound that states a term equal to itself is proved as it is written, and neither checker computes the term: a `zip` of a list of twenty thousand with itself, whose hidden bound compares the one length twice.
#[test]
fn a_term_compared_with_itself_is_computed_by_neither_checker() {
    let source = r#"
        use /std/{List, Nat, Io}
        pub def paired() -> Nat =>
            let numbers = List/range(0, 20000);
            List/length(List/zip(numbers, numbers));
        Io/pure(())
        "#;

    assert_eq!(typecheck_within(25_000, source), Ok(()));
}

/// A proof in an arm is judged inside a small budget beside a value a hundred million steps from its answer, in both checkers, whether it says nothing of the value or states it equal to itself: its type names what the value does, and a type is put to no equation of the arm, which would compute the value to compare it with a type.
#[test]
fn a_proof_in_an_arm_computes_no_matched_value_its_type_does_not_ask_for() {
    for proved in ["x", "a"] {
        let source = fill!(
            r#"
            use /std/{Eq, Io, Nat}
            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def same(n: Nat) -> Eq()(n, n) => Eq/refl();
            pub def at(x: Nat) -> Nat =>
                let a = slow(100000000) + x;
                match a
                | 0 => 0
                | v + 1 => let _p: Eq()(${proved}, ${proved}) = same(${proved}); 1
                end;
            Io/pure(())
            "#,
            proved
        );

        assert_eq!(typecheck_within(100_000, &source), Ok(()), "{proved}");
    }
}

/// A clash the budget cannot finish is not concluded, at any budget. `countdown(2000)` is `0`, so `Eq()(countdown(2000), 0)` is inhabited — and `zero` proves it by induction without running the recursion, a cheap proof of an expensive equation. The arm of `match h end` may be left out only where the two forcings of `refl`'s binder definitely clash; they never do, because the two sides are one number. A budget that cannot reduce the recursion leaves them undecided and one that can holds them one, so the program is refused at every budget, below for exhaustion and above for the arm.
///
/// What an acceptance between the two would be: the arm excused at an equation `zero(2000)` inhabits, and `_absurd(zero(2000))` a closed inhabitant of `False`. The three budgets are the three refusals the sweep finds — reduction out of steps, conversion out of steps, and the arm demanded — so an acceptance window opening anywhere between them fails here.
const A_CLASH_OVER_AN_EQUATION_A_LEMMA_INHABITS: &str = r#"
    use /std/{Nat, Eq, Io}
    use /std/Bool/{False}

    def countdown(n : Nat) -> Nat =>
        match n
        | 0 => 0
        | k + 1 => countdown(k)
        end;

    def zero(n : Nat) -> Eq()(countdown(n), 0) =>
        match n
        | 0 => Eq/refl()
        | k + 1 => zero(k)
        end;

    def _absurd(h : Eq()(countdown(2000), 0)) -> False =>
        match h end;

    Io/pure(())
    "#;

#[test]
fn a_clash_the_budget_cannot_finish_is_not_concluded() {
    for budget in [1_000, 10_000, 100_000] {
        let report = typecheck_within(budget, A_CLASH_OVER_AN_EQUATION_A_LEMMA_INHABITS)
            .expect_err("the budget concluded a clash over two terms it holds equal");

        assert!(
            report.contains("budget spent") || report.contains("no arm matches"),
            "at {budget}: {report}",
        );
    }
}

/// Two independent recursions, reduced in one declaration.
const TWO_RECURSIONS_COLD: &str = r#"
    use /std/{Nat, Eq, Io}

    def f(n : Nat) -> Nat =>
        match n
        | 0 => 0
        | k + 1 => f(k)
        end;

    def g(n : Nat) -> Nat =>
        match n
        | 0 => 1
        | k + 1 => g(k)
        end;

    def _both() -> Eq()((f(2000), g(2000)), (0, 1)) => Eq/refl();

    Io/pure(())
    "#;

/// The same, under a declaration that has already reduced one of the two.
const TWO_RECURSIONS_WARMED: &str = r#"
    use /std/{Nat, Eq, Io}

    def f(n : Nat) -> Nat =>
        match n
        | 0 => 0
        | k + 1 => f(k)
        end;

    def g(n : Nat) -> Nat =>
        match n
        | 0 => 1
        | k + 1 => g(k)
        end;

    def _warm() -> Eq()(f(2000), 0) => Eq/refl();

    def _both() -> Eq()((f(2000), g(2000)), (0, 1)) => Eq/refl();

    Io/pure(())
    "#;

/// A declaration's verdict does not follow what was compiled before it. `_both` reduces two recursions no unfolding makes one — `f` answers `0` where `g` answers `1`, so neither side's reduct is the other's — and a declaration that has already reduced `f(2000)` stands before it. Every memo is cleared where the budget is restored, so the second declaration pays for `f(2000)` again and both programs have one edge.
///
/// The margin is what gives it teeth: one recursion alone is answered in well under the lower budget here and the two only above it, so a memo crossing the boundary would buy `_both` the whole of `f(2000)` — most of what the pair costs — and carry the warmed program under the budget it is asserted to be refused inside. Reading `cold` at both budgets is what says the two bracket the edge rather than sitting on one side of it.
#[test]
fn a_declarations_verdict_does_not_follow_a_warm_neighbour() {
    for source in [TWO_RECURSIONS_COLD, TWO_RECURSIONS_WARMED] {
        typecheck_within(170_000, source).expect_err("answered inside a budget below its edge");
        assert_eq!(typecheck_within(240_000, source), Ok(()));
    }
}

/// A type written twice is one type with nothing in it computed, however its operator's dictionary is found, a carrier's own, one built from another or one a method's call names, and at whatever sort its families are. A proof of another type is refused by what differs.
#[test]
fn a_type_written_twice_is_one_with_nothing_computed() {
    let program = |stated: &str, asked: &str| {
        fill!(
            r#"
            use /std/{Bool, Nat, Option, Eq}
            use /std/ops/{Eql}
            use /std/Bool/{Holds}
            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def hand(n: Nat, o: Option(Nat), p: ${stated}) -> ${asked} => p;
            /std/print("")
            "#,
            stated,
            asked
        )
    };

    for type_ in [
        "Holds(slow(100000000) == n)",
        "Holds(slow(100000000) < n)",
        "Holds(Eql/eql(slow(100000000), n))",
        "Holds(Option/some(slow(100000000)) == o)",
        "Eq()(slow(100000000) == n, true)",
    ] {
        typecheck_within(200_000, &program(type_, type_))
            .unwrap_or_else(|error| panic!("{type_}: {error}"));
    }

    let refused = typecheck_within(
        200_000,
        &program("Holds(slow(3) == n)", "Holds(slow(3) < n)"),
    )
    .expect_err("an equality is no order");
    assert!(refused.contains("type mismatch"), "{refused}");
}
