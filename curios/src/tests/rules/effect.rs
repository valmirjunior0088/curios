//! An effect is not a value: what may be a scrutinee, an argument, or inhabit a pure arrow, and what may take a description apart.

use {super::test_support::*, crate::test_support::*, curios_elab::Error};

// The arm rule at its one arm with no case value of its own. A `| _ =>` catch-all binds nothing and refines no index, so the only instance it can be checked at is the scrutinee's — which is the instance the elimination then hands its caller.
//
// This is a disagreement between the two checkers rather than a route to `False`: the elaborator checks the catch-all at the actual scrutinee, and a certifier reading the goal's scrutinee at the family *type* `/Three` would refuse this program with `/Three` standing in both term positions of the `Eq`. That direction fails closed — nothing well-typed inhabits an expectation with a type substituted for a value — but the certifier's own judgment is the one that matters, and it would establish nothing about the scrutinee for any catch-all it accepted. No prelude catch-all has a scrutinee-dependent goal, so this fixture is where the rule is asked.
//
// The instance is pinned where the rule lives, in `curios_cert::certifier::infer::eliminate::coverage_tests`: `a_catch_all_sees_its_own_scrutinee` with its control `a_catch_all_at_another_value_of_the_family_is_refused`, which asserts the expectation itself so that not checking the catch-all cannot pass for closing the hole.
#[test]
fn a_catch_all_is_checked_at_its_scrutinee() {
    assert_eq!(run(A_CATCH_ALL_IS_CHECKED_AT_ITS_SCRUTINEE), b"1");
}

// The purity premise every refinement rests on: an arm is reached only when its scrutinee *equals* the case's value, which a term of non-`Io` type does because it denotes one value. An effectful read does not — two occurrences of `Box/get(c)` around a change of the box would denote two values, refining both would re-read `p : Eq()(Box/get(c), true)` at `Eq()(false, true)` in the inner arm, which is `/std/Bool/False`, in an arm the run reaches. Its type is `Io(Bool)`, opaque and with no cases, so nothing lets the program treat it as a `Bool`, and the refusal names `Io`. The control forces the read once and matches the `Bool` it yields, which the refusal leaves a description.
#[test]
fn an_effectful_scrutinee_is_not_a_value() {
    control(
        r#"
        use /std/{Box, Bool, Str}

        def entry() -> /std/Io({}) =>
            let c = Box/new(true)!;
            let read = Box/get(c)!;

            let forged : Str =
                match read
                | true =>
                    let done = Box/change(c, (_: Bool) => (false, ()));
                    match read
                    | true => "second read true"
                    end
                | false => "first read false"
                end;

            /std/print(forged);
        entry()
        "#,
        b"second read true",
    )
    .refused(&[
        ("let read = Box/get(c)!;", "let read = Box/get(c);"),
        ("{Box, Bool, Str}", "{Box, Eq, Bool, Str}"),
        ("let done =", "let p : Eq()(read, true) = Eq/refl(); let done ="),
        (r#"| true => "second read true""#, r#"| true => "second read true" | false => match p end"#),
    ])
    .by_elaborator_in(
        "/entry",
        |error| matches!(error, Error::TypeMismatch { inferred, expected, .. } if pinned(inferred) == "Io(Bool)" && pinned(expected) == "Bool"),
    );
}

/// Asserted on the *argument*: the fixture uses `Box/get(c) : Io(Bool)`, which `f : (Bool) -> Bool` does not take, so the derivation is refused at the first occurrence and never reaches a refinement at all. The control's read is the value `true`.
#[test]
fn an_effect_behind_a_stuck_head_is_not_an_argument() {
    control(
        r#"
        use /std/{Box, Eq, Bool, Str}

        def entry() -> /std/Io({}) =>
            /std/print(
                ((f : (Bool) -> Bool,
                  g : (Bool) -> Bool,
                  h : (x : Bool) -> Eq()(g(x), f(x)),
                  c : Box(Bool)) =>
                    let read = true;
                    match f(read)
                    | true =>
                        let step(p : Eq()(g(read), true)) -> Str =>
                            let done = Box/change(c, (_: Bool) => (false, ()));
                            match g(read)
                            | true => "second read true"
                            | false => match p end
                            end;
                        step(h(read))
                    | false => "first read false"
                    end
                )((b) => b, (b) => b, (x) => Eq/refl(), Box/new(true)!)
            );
        entry()
        "#,
        b"second read true",
    )
    .refused(&[
        ("let read = true;", "let read = Box/get(@Bool, c);"),
    ])
    .by_elaborator_in("/entry", |error| {
        matches!(error, Error::TypeMismatch { inferred, expected, .. } if pinned(inferred) == "Io(Bool)" && pinned(expected) == "Bool")
    });
}

/// Asserted on the offending *argument*: the refusal is that `(b) => Box/get(c)` cannot be passed where a `(Bool) -> Bool` is wanted, so the description type has to appear in the diagnostic. A fixture refused anywhere else — at the cell, at `Eq/refl`, at an arm — would not produce that, and this file's rule is that a rule test asserts its own diagnostic. The control's function answers `true`.
#[test]
fn an_effect_cannot_inhabit_a_pure_arrow() {
    control(
        r#"
        use /std/{Box, Eq, Bool, Str}
        use /std/Bool/{False}

        def forge(f : (Bool) -> Bool, c : Box(Bool), p : Eq()(f(true), true)) -> Str =>
            let done = Box/change(c, (_: Bool) => (false, ()));
            match f(true)
            | false =>
                let contradiction : False = p;
                match contradiction end
            | true => "no contradiction"
            end;

        def entry() -> /std/Io({}) =>
            /std/print(
                ((c : Box(Bool)) =>
                    ((f : (Bool) -> Bool) =>
                        match f(true)
                        | true => forge(f, c, Eq/refl())
                        | false => "first read false"
                        end
                    )((b) => true)
                )(Box/new(true)!)
            );
        entry()
        "#,
        b"no contradiction",
    )
    .refused(&[
        ("((b) => true)", "((b) => Box/get(c))"),
    ])
    .by_elaborator_in("/entry", |error| {
        matches!(error, Error::TypeMismatch { inferred, expected, .. } if pinned(inferred) == "Io(Bool)" && pinned(expected) == "Bool")
    });
}

// The control the four refusals below are read against, and what makes them the only thing in the way: a description of a computation yielding `False` is *constructible*. `exit` is typed `(@A : Type, Byte) -> Io(A)`, so no proposition may be its result — but a carrier with no constructors may, and `bind`'s continuation receives the `Empty` and eliminates it into `False` inside another description. The program compiles and runs, which is what the decision means by an inhabitant of `Io(False)` proving nothing.
#[test]
fn a_description_of_a_contradiction_still_compiles() {
    assert_eq!(run(A_DESCRIPTION_OF_A_CONTRADICTION_STILL_COMPILES), b"ok");
}

// No match case. The carrier has no constructors, which is exactly the shape the zero-arm match eliminates — so the one rule that takes a type apart without naming a case is the first thing to try on a description, and `Io(Empty)` would hand `False` out of the fixture above. The refusal names the head's type, so it is the carrier that is refused and not the arity. Its own control eliminates an `Empty` it is handed.
#[test]
fn a_description_is_no_empty_type() {
    control(
        r#"
        use /std/{Proc}
        use /std/Bool/{False}

        induct Empty : pub Type end

        def boom(e : Empty) -> False =>
            match e end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("def boom(e : Empty) -> False", "def boom() -> False"),
        ("match e end;", "match Proc/exit(@Empty, 1) end;"),
    ])
    .by_elaborator_in("/boom", |error| {
        matches!(error, Error::NotAInductType { no_arms: true, .. })
    });
}

// No projection, which is the elimination that meets no guard at all: a field read answers whatever the record holds, so a description that read as a record of its payload would hand it out with nothing to check. Its own control projects a record it is handed.
#[test]
fn a_description_is_no_record() {
    control(
        r#"
        use /std/{Proc}
        use /std/Bool/{False}

        induct Empty : pub Type end

        def absurd(e : Empty) -> False =>
            match e end;

        def boom(r : {Empty, Empty}) -> False =>
            absurd(r.0);

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        (
            "def boom(r : {Empty, Empty}) -> False",
            "def boom() -> False",
        ),
        ("absurd(r.0);", "absurd(Proc/exit(@Empty, 1).0);"),
    ])
    .by_elaborator_in("/boom", |error| matches!(error, Error::NotATuple { .. }));
}

// An eliminator in any spelling, and the one spelling a program may declare for itself: `Monad/Lift(M, N)`'s `lift` carries an action from one monad into another, and `N` is the caller's to choose. Chosen as a nominal wrapper, the embedding is `(Io(A)) -> Box(A)`, whose only honest body needs the `A` — so the whole discipline reduces to there being no term of `(Io(A)) -> A`, and the refusal stands in the witness where the author would write one. A lambda-shaped identity monad cannot even be keyed, which is why this is stated over a struct. Its own control lifts `Box` into itself.
#[test]
fn a_description_cannot_be_carried_out_of_its_monad() {
    control(
        r#"
        use /std/{Io, Proc}
        use /std/ops/{Monad}
        use /std/Bool/{False}

        induct Empty : pub Type end

        struct Box(A : Type) : pub Type { held : A }

        satisfy Monad(Box) {
            pure(@_, a) => Box { held = a },
            bind(@_, @_, m, f) => f(m.held),
        }

        satisfy Monad/Lift(Box, Box) {
            lift(@_, m) => Box { held = m.held },
        }

        def carried(@A : Type, a : Box(A)) -> Box(A) =>
            Monad/lift(a);

        let boom = carried;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("satisfy Monad/Lift(Box, Box) {\n            lift(@_, m) => Box { held = m.held },", "satisfy Monad/Lift(Io, Box) {\n            lift(@_, m) => Box { held = m },"),
        ("a : Box(A)) -> Box(A)", "a : Io(A)) -> Box(A)"),
        ("let boom = carried;", "def boom() -> False =>\n            match carried(Proc/exit(@Empty, 1)).held end;"),
    ])
    .by_elaborator_in("/witness~/std/ops/Monad/Lift(Io, /Box)", |error| {
        matches!(error, Error::TypeMismatch { inferred, expected, .. } if pinned(inferred) == "Io(?⁰)" && pinned(expected) == "?⁰")
    });
}

// The carrier is opaque to conversion as well, which is the eliminator a transport would need: held one with what it yields, `Eq/refl()` would inhabit the identification and `Eq/subst` would do the rest, with no elimination of a description written anywhere. It is asserted here rather than in the law suite because it is this rule that rests on it. Its own control equates the description with itself.
#[test]
fn a_description_is_not_what_it_yields() {
    control(
        r#"
        use /std/{Io, Eq}

        induct Empty : pub Type end

        def _one : Eq()(Io(Empty), Io(Empty)) = Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("Eq()(Io(Empty), Io(Empty))", "Eq()(Io(Empty), Empty)"),
    ])
    .by_elaborator_in("/_one", |error| matches!(error, Error::TypeMismatch { inferred, expected, .. } if pinned(inferred) == "/std/Eq/Eq(Type)(Io(/Empty), Io(/Empty))" && pinned(expected) == "/std/Eq/Eq(Type)(Io(/Empty), /Empty)"));
}

// A description is taken apart by no elimination: matched by a family's case, projected, or split by a `Bool` case form. `curios_cert`'s `recheck::intrinsic_tests` puts the module to the certifier under this name. The control takes apart a `Wrap`, a record and a `Bool`.
#[test]
fn a_description_is_taken_apart_by_no_elimination() {
    control(
        r#"
        use /std/{Io, Bool}
        use /std/Bool/{False}

        pub induct Wrap(A: Prop): Type
        | mk(a: A)
        end

        pub def matched(io: Wrap(False)) -> False => match io | mk(a) => a end;
        pub def projected(io: {False, False}) -> False => io.0;
        pub def split(io: Bool) -> Bool => match io | true => true | false => false end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("matched(io: Wrap(False))", "matched(io: Io(False))"),
        ("projected(io: {False, False})", "projected(io: Io(False))"),
        ("split(io: Bool)", "split(io: Io(Bool))"),
    ])
    .by_elaborator_in("/matched", |error| {
        matches!(error, Error::NotAInductType { .. })
    })
    .by_elaborator_in("/projected", |error| {
        matches!(error, Error::NotATuple { .. })
    })
    .by_elaborator_in("/split", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}
