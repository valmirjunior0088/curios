//! A spine's arguments and the proofs they carry: where an argument is typed, and two calls of one definition compared before either unfolds.

use {super::test_support::*, crate::test_support::*, curios_common::fill, curios_elab::Error};

// **The position this row is about is typed.** `p` and `q` inhabit one proposition, so they are interchangeable at their own type — and as arguments of an opaque head they meet the head's telescope rather than a comparison handed no type, where irrelevance is asked only of a type a lookup gives.
//
// A variable head has a typed context after all: it was assumed or declared at a function type, and its telescope is what its arguments inhabit, exactly as a declaration's field telescope is what a field inhabits. Reading it is a lookup rather than an inference, so the spine costs nothing more and conversion consults nothing new. A universe instance of a variable and a `rec` member carry one the same way, and so does an application or a projection of such a head. A stuck elimination and an operation at a type its operands state carry one too. What hands back no telescope is a binder at the stand-in its arm opens it at where no lookup types the scrutinee, which no checked term reaches.
#[test]
fn a_spine_argument_compares_at_the_heads_domain() {
    assert_eq!(run(A_SPINE_ARGUMENT_COMPARES_AT_THE_HEADS_DOMAIN), b"1");
}

// **A spine's arguments are compared at the types its head assigns under every head a lookup types.** Past a curried head and past a projected one the certifier compared the arguments with no type, so two proofs of one proposition stayed apart there where the elaborator, which reads the head's type whatever the head is, had accepted them. The refusal beside it is a relevant argument in the same position.
#[test]
fn a_spines_arguments_are_typed_under_a_curried_and_a_projected_head() {
    assert_eq!(
        run(A_SPINES_ARGUMENTS_ARE_TYPED_UNDER_A_CURRIED_AND_A_PROJECTED_HEAD),
        b"1"
    );
}

// A relevant argument past a curried head keeps two applications apart. The control applies the head to one argument at both.
#[test]
fn a_relevant_argument_past_a_curried_head_stays_apart() {
    control(
        r#"
        use /std/{Eq, Nat}

        def apart(a : Nat, b : Nat, c : (Nat) -> (Nat) -> Nat, x : Eq()(c(0)(a), 0))
            -> Eq()(c(0)(a), 0) => x;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("-> Eq()(c(0)(a), 0) => x", "-> Eq()(c(0)(b), 0) => x")])
    .by_elaborator_in("/apart", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// **An operation at a type its operands state types its spine, as a variable does.** A read off a list of functions is a neutral of the element type, which neither checker's lookup read, so the elaborator compared the arguments it is applied to at no type and refused two that are one at theirs. The certifier held the pair as it is written, where the read is still a call of its definition. The refusal beside it is a relevant argument in the same position.
#[test]
fn a_spines_arguments_are_typed_under_a_list_read() {
    control(
        r#"
        use /std/{Eq, List, Nat}
        use /std/Bool/{Holds}

        def spine(
            fs : List(({}) -> Nat), xs : List({}), v : {}, i : Nat,
            @p : Holds(i < List/length(fs)), @q : Holds(i < List/length(xs))
        ) -> Eq()((List/get(fs, i))(List/get(xs, i)), (List/get(fs, i))(v)) => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "fs : List(({}) -> Nat), xs : List({}), v : {}",
        "fs : List((Nat) -> Nat), xs : List(Nat), v : Nat",
    )])
    .by_elaborator_in("/spine", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// **Two applications of one definition are decided by their spines before either is unfolded, in both checkers.** Forced first the two are one as well, since a call stuck on its proof is kept as the call it is and its spine is compared there; what the rule alone holds is `tests::runaways`'s `two_calls_no_budget_runs_are_one_by_their_arguments`.
#[test]
fn a_definition_applied_to_two_proofs_converts_before_unfolding() {
    assert_eq!(
        run(A_DEFINITION_APPLIED_TO_TWO_PROOFS_CONVERTS_BEFORE_UNFOLDING),
        b"1"
    );
}

// **The spines are compared on the pair as posed, at whatever type, and whatever spells the two calls.** At a function or a record type the certifier fires eta by the type, and tried after it the spine rule never ran: eta hands on each call applied or projected, no call of a definition at its head, both calls unfolded, and the two proofs were a stuck match's scrutinees. The certifier alone refused the first two programs. The third is the definition's call applied once more, a curried spine, which the certifier's rule did not look through and the elaborator's did. The fourth was the elaborator's to refuse: `Eq/refl()`'s implicit is solved to the first call, the goal that follows spells that side as the metavariable, and its rule read the side as written.
//
// The refusal beside it is two calls that differ in an argument that matters, which no spine comparison identifies.
#[test]
fn two_calls_of_one_definition_convert_by_their_spines_at_any_type() {
    assert_eq!(
        run(TWO_CALLS_OF_ONE_DEFINITION_CONVERT_BY_THEIR_SPINES_AT_ANY_TYPE),
        b"1"
    );
}

// The control is the two calls at one argument.
#[test]
fn two_calls_that_differ_in_a_relevant_argument_stay_apart() {
    control(
        r#"
        use /std/{Eq, Nat}

        def shift(m : Nat) -> (Nat) -> Nat => (x : Nat) => x + m;

        def apart(a : Nat, b : Nat, g : (Nat) -> Nat, x : Eq(@((Nat) -> Nat))(shift(a), g))
            -> Eq(@((Nat) -> Nat))(shift(a), g) => x;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "-> Eq(@((Nat) -> Nat))(shift(a), g) => x",
        "-> Eq(@((Nat) -> Nat))(shift(b), g) => x",
    )])
    .by_elaborator_in("/apart", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// **Two calls of one definition converge wherever they sit, whichever rule reaches them.** The spine rules decide the pair only while it is still spelled as two calls. Under a lambda's body, a tuple's component, a `let`'s value, a list's element, a `match`'s scrutinee, an operation's operand and a projection's head, reduction reaches the call first and unfolds it, and the two proofs become a stuck elimination's scrutinees, which were compared with no type and held apart: by the certifier alone under the first two, by both checkers under the rest, and by the elaborator alone at a curried call read by reflexivity. A scrutinee is compared at the type a lookup gives it, where that is a proposition, so the unfolded forms converge and the verdict no longer follows which spelling survived. The last program is a proof past a stuck `match`'s head, an argument neither checker types, read the same way.
//
// The refusal beside it is two calls that differ in an argument that matters, under a `let`: the lookup types it at `Nat`, where nothing ends the comparison.
#[test]
fn two_calls_of_one_definition_convert_wherever_they_sit() {
    assert_eq!(
        run(TWO_CALLS_OF_ONE_DEFINITION_CONVERT_WHEREVER_THEY_SIT),
        b"1"
    );
}

// The control is the two calls at one argument.
#[test]
fn two_calls_that_differ_in_a_relevant_argument_stay_apart_wherever_they_sit() {
    control(
        r#"
        use /std/{Eq, Nat}

        def halved(m : Nat) -> Nat => match m | 0 => 0 | k + 1 => k end;

        def apart(a : Nat, b : Nat)
            -> Eq(@(Nat))((() => let z = halved(a); z)(), (() => let z = halved(a); z)()) => Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "(() => let z = halved(a); z)()) => Eq/refl()",
        "(() => let z = halved(b); z)()) => Eq/refl()",
    )])
    .by_elaborator_in("/apart", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// **Two calls of one definition are one by their spines where nothing unfolds it, whatever a guard says of one of them.** `steps` is not shown to end, and the match on `steps(n, 0)` answers that call as it is written and not `steps(n + 0, 0)`, so forced first the two were `0` and a call, and the certifier refused what the elaborator had accepted. The control beside it is the same claim over a recursion that ends; the refusal is a call at another argument.
#[test]
fn two_calls_of_a_definition_nothing_unfolds_convert_under_a_guard_on_one_of_them() {
    let program = |call: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq, Bool}

            def steps(n: Nat, count: Nat) -> Nat =>
                match n <= 1
                | true => count
                | false => match n % 2 | 0 => steps(n / 2, count + 1) | _ => steps(3 * n + 1, count + 1) end
                end;
            def down(n: Nat, count: Nat) -> Nat => match n | 0 => count | k + 1 => down(k, count + 1) end;
            def two(b: Bool, e: Eq()(b, false)) -> Nat => 2;
            def looping(h: (Nat, Nat) -> Bool, n: Nat) -> Nat =>
                match steps(n, 0)
                | 0 => match h(steps(n, 0), n) | true => 0 | false => two(h(${call}, n), Eq/refl()) end
                | _ + 1 => 0
                end;
            def ending(h: (Nat, Nat) -> Bool, n: Nat) -> Nat =>
                match down(n, 0)
                | 0 => match h(down(n, 0), n) | true => 0 | false => two(h(down(n + 0, 0), n), Eq/refl()) end
                | _ + 1 => 0
                end;

            /std/print("ok")
            "#,
            call
        )
    };

    for call in ["steps(n, 0)", "steps(n + 0, 0)", "steps(0 + n, 0)"] {
        assert_eq!(run(&program(call)), b"ok", "`{call}`");
    }

    control(&program("steps(n + 0, 0)"), b"ok")
        .refused(&[("steps(n + 0, 0)", "steps(n + 1, 0)")])
        .by_elaborator_in("/looping", |error| {
            matches!(error, Error::TypeMismatch { .. })
        });
}

// The same pair where the definition mentions `Eq`, which makes it universe-polymorphic: each occurrence is an instance at levels of its own. Its heads are compared after the spines, which is when their levels are identified; a spine rule matching a bare variable head only would refuse it.
#[test]
fn a_polymorphic_definition_applied_to_two_proofs_converts() {
    assert_eq!(
        run(A_POLYMORPHIC_DEFINITION_APPLIED_TO_TWO_PROOFS_CONVERTS),
        b"1"
    );
}

// An intrinsic carries its proofs as operands, compared at the proposition `Intrinsic::signature` declares for each, so two proofs of one bound meet irrelevance there. The two heads differ, so neither spine rule decides the pair and both sides unfold to the division itself.
#[test]
fn an_intrinsic_applied_to_two_proofs_converts_at_their_proposition() {
    assert_eq!(
        run(AN_INTRINSIC_APPLIED_TO_TWO_PROOFS_CONVERTS_AT_THEIR_PROPOSITION),
        b"1"
    );
}

// A recursive function passing a proof along. Its call stuck on `n` is kept folded, forced or not, so the two are compared by their spines, the proofs at the function's own type for them, and neither is unfolded.
#[test]
fn a_recursive_function_carrying_a_proof_converts_without_unfolding() {
    assert_eq!(
        run(A_RECURSIVE_FUNCTION_CARRYING_A_PROOF_CONVERTS_WITHOUT_UNFOLDING),
        b"1"
    );
}

// The same function eliminating its proof in an arm. Its two calls are compared by their spines as the ones above are, so the two eliminations are never reached.
#[test]
fn a_recursive_function_matching_its_proof_converts() {
    assert_eq!(run(A_RECURSIVE_FUNCTION_MATCHING_ITS_PROOF_CONVERTS), b"1");
}

// **Irrelevance decides a goal before either side is reduced, in the elaborator as in the certifier, wherever nothing is flexible.** `spin` walks its argument, so the proof `spin(100000000000)` is a hundred billion steps from its constructor, and the same walk at a data type runs out of steps: a checker that reduced a proof to learn it equals another would never answer. Compared at the proposition, the two are one before either is read.
#[test]
fn a_proof_is_not_reduced_to_compare_it_with_another() {
    assert_eq!(run(A_PROOF_IS_NOT_REDUCED_TO_COMPARE_IT_WITH_ANOTHER), b"1");
}

// **A later argument is checked at the type the earlier ones state as they elaborated.** `At`'s second index and `Tag`'s second parameter are typed by the first, so `(W, w)` checks `w` at the type `W` names. Opened at `W` as written, a name not yet resolved, the entry was no type `w` has, and every family, constructor and structure whose telescope a name typed was refused, `` inferred: `/W` `` against `` expected: `/W` ``. The refusal puts a value of another type at the dependent index.
#[test]
fn a_later_argument_is_checked_at_the_type_an_earlier_one_elaborated_to() {
    control(
        r#"
        use /std/{Nat}

        struct W: pub Type { a: Nat }

        induct At: (A: Type, a: A) -> Type
        | mk(w: W): (W, w)
        end

        struct Tag(A: Type, a: A): pub Type { n: Nat }

        def read(w: W, x: At(W, w)) -> Nat =>
            match x | mk(v) => v.a end;

        let w = W { a = 3 };
        let t: Tag(W, w) = Tag(W, w) { n = 4 };

        /std/print(Nat/to_str(read(w, At/mk(w)) + t.n))
        "#,
        b"7",
    )
    .refused(&[("x: At(W, w)", "x: At(W, 3)")])
    .by_elaborator_in("/read", |error| matches!(error, Error::TypeMismatch { .. }));
}
