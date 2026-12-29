//! A proof in size-change: it is below the proof a case takes it out of only where its constructor names what it proves, and it is handed on only at that name, and at the instance its size is of. Each recursion here that is not shown to end takes an equation between two propositions that imply one another, or stands beside one that does, and shown to end it would prove `False` of a program that takes any two such as equal.
//!
//! The rule is the totality decision's, *A proposition's own case is structure, at a least derivation* (`documentation/design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md`), and what it answers to is `documentation/design/theory/nothing-tells-two-equivalent-propositions-apart.md`.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_common::{DEFECT_LINE, fill},
};

/// What the programs of [`moved`] are written over.
const DEEP: &str = r#"
use /std/{Bool, Eq, Nat, print}
use /std/Bool/{False, True}

induct Deep: (Nat) -> pub Prop | zero(): (0) | succ(@n: Nat, p: Deep(n)): (n + 1) end
def deep(n: Nat) -> Deep(n) => match n | 0 => Deep/zero() | m + 1 => Deep/succ(deep(m)) end;
def Row(n: Nat) -> ({}) -> Prop => (_) => Deep(n);
"#;

/// A proposition held as data, so that what an arm says of a call of `g` says what a proof at it proves: `g(x)` at one proposition and `g(y)` at another, and then `x` at `y`.
const HELD: &str = r#"
induct Held: pub Type | held(it: Prop) end
def it(h: Held) -> Prop => match h | held(p) => p end;
"#;

/// `program` over [`DEEP`] is taken where it answers `True` and calls itself nowhere, and refused by the certifier with `answers` edited to `False` and `call` made in place of its answer: a proof is taken there at another instance than the one its size is of.
fn moved(program: &str, answers: &[(&str, &str)], call: &str) {
    let edits = answers
        .iter()
        .copied()
        .chain([("True/qed()", call)])
        .collect::<Vec<_>>();
    control(&format!("{DEEP}{program}\nprint(\"ok\")"), b"ok")
        .refused(&edits)
        .by_certifier_in("/fall", |error| {
            matches!(error, curios_cert::Error::SizeMoved { .. })
        });
}

/// What a case takes out of a proof at a variable has no size, whatever the variable is equated with: through a family over its parameter, out of a tuple, with the proof declared at the family and its parameter alone equated, as a function put for the proof it answers, beneath a second family whose own case names the first, and out of a value whose type waits on a case.
#[test]
fn a_step_to_what_a_variable_stands_for_is_no_descent() {
    let wrap = "induct Wrap(A: Prop): pub Prop | wrap(a: A) end";
    let layers = "induct Lay(A: Prop): pub Prop | lay(a: A) end
        induct Tie(Z: Prop): pub Prop | tie(w: Lay(Z)) end";
    let picked = "induct Sq(A: Type): pub Prop | sq(a: A) end
        induct D(X: Prop): pub Type | d(k: {Nat, X}) end
        def Pick(b: Bool, Z: Prop) -> Type =>
            match b | true => {Nat, Sq(D(Z))} | false => Nat end;
        def read(b: Bool, Z: Prop, l: Eq()(Z, Sq(D(Z))), s: Holds(b), x: Pick(b, Z), no: False) -> False =>
            match b | true => match x.1 | sq(a) => no end | false => match s end end;";
    for (declared, parameters, body, handed) in [
        (
            wrap,
            "X: Prop, Y: Prop, e: Eq()(X, Wrap(Y)), k: Eq()(Y, Wrap(Y)), h: X",
            "match e | refl() => match h | wrap(a) => no end end",
            "fall(Y, Y, k, k, a, no)",
        ),
        (
            "",
            "X: Prop, Y: Prop, e: Eq()(X, {Y, Y}), k: Eq()(Y, {Y, Y}), h: X",
            "match e | refl() => no end",
            "fall(Y, Y, k, k, h.0, no)",
        ),
        (
            wrap,
            "Y: Prop, Z: Prop, k: Eq()(Y, Wrap(Z)), l: Eq()(Z, Wrap(Z)), h: Wrap(Y)",
            "match h | wrap(a) => match k | refl() => no end end",
            "fall(Z, Z, l, l, a, no)",
        ),
        (
            "induct Two: pub Prop | two(f: (False) -> Two) end",
            "X: Prop, e: Eq()(X, Two), k: Eq()((False) -> Two, Two), h: X",
            "match e | refl() => match h | two(f) => no end end",
            "fall((False) -> Two, k, k, f, no)",
        ),
        (
            layers,
            "Y: Prop, Z: Prop, k: Eq()(Y, Tie(Z)), l: Eq()(Z, Tie(Z)), w: Lay(Y)",
            "match w | lay(a) => match k | refl() => match a | tie(w2) => no end end end",
            "fall(Z, Z, l, l, w2, no)",
        ),
        (
            picked,
            "Y: Prop, Z: Prop, m: Eq()(Y, Sq(D(Z))), l: Eq()(Z, Sq(D(Z))), h: D(Y)",
            "match h | d(k) => match m | refl() => read(true, Z, l, True/qed(), k, no) end end",
            "fall(Z, Z, l, l, a, no)",
        ),
    ] {
        let source = fill!(
            r#"
        use /std/{Bool, Eq, Nat, print}
        use /std/Bool/{False, Holds, True}

        ${declared}

        def fall(${parameters}, no: False) -> False => ${body};

        print("ok")
        "#,
            declared,
            parameters,
            body,
        );
        control(&source, b"ok").loops("/fall", &[("=> no end", &format!("=> {handed} end"))]);
    }
}

/// `True` and `Link` hold together, so a program that takes two equivalent propositions as equal has `k`, and a proof goes from one to the other through `X`. `lift` takes `p` out of a datum and hands it to `lower` as `${handed}`, which reads a `Link` back out of it.
fn lifted(carrier: &str, handed: &str, parameter: &str, case: &str) -> String {
    fill!(
        r#"
        use /std/{Eq, Nat, print}
        use /std/Bool/{False, True}

        induct Held(A: Prop): pub Type | held(p: A) end
        induct Link: pub Prop | link(b: Held(True)) end
        ${carrier}

        def lift(X: Prop, e: Eq()(X, Link), k: Eq()(True, Link), d: Held(X), no: False) -> False =>
            match d | held(p) => match e | refl() => ${handed} end end;
        def lower(k: Eq()(True, Link), ${parameter}, no: False) -> False => ${case};

        print("ok")
        "#,
        carrier,
        handed,
        parameter,
        case,
    )
}

/// A datum counts no proof it holds, so what is taken out of one has no size, and neither has a datum taken out of that: `lift` does not descend by the `b` that `lower` reads out of `p`, rebuilt inside another datum, read back out of a structure, answered by a function a structure holds, written there or by a definition, handed on as it is, or left in the datum it came in.
#[test]
fn a_proof_a_datum_holds_has_no_size_however_it_is_handed_on() {
    let read = "match q | link(b) => no end";
    let kept = format!("match m | kept(q) => {read} end");
    let held = format!("match m | held(q) => {read} end");
    let reader = "struct Reader: pub Type { get: (Nat) -> Link }";
    let defined =
        format!("{reader} def reader(q: Link) -> Reader => Reader {{ get = (_n) => q }};");
    for (carrier, handed, parameter, case) in [
        (
            "induct Kept: pub Type | kept(q: Link) end",
            "lower(k, Kept/kept(p), no)",
            "m: Kept",
            kept.as_str(),
        ),
        (
            "struct Carried: pub Type { q: Link }",
            "let z: Carried = Carried { q = p }; lower(k, z.q, no)",
            "q: Link",
            read,
        ),
        (
            reader,
            "lower(k, Reader { get = (_n) => p }.get(0), no)",
            "q: Link",
            read,
        ),
        (
            defined.as_str(),
            "lower(k, reader(p).get(0), no)",
            "q: Link",
            read,
        ),
        ("", "lower(k, p, no)", "q: Link", read),
        ("", "lower(k, d, no)", "m: Held(Link)", held.as_str()),
    ] {
        control(&lifted(carrier, handed, parameter, case), b"ok").loops(
            "/lift",
            &[("link(b) => no", "link(b) => lift(True, k, k, b, no)")],
        );
    }
}

/// A proof handed to a callback has no size there, for the callback may be held at another proposition than its callee applies it at: `inner` applies its function to a proof below `h`, at `Even(0)`, and `outer` holds that function at an `X` it equates with `Even(0)`, which is `Even(2)` to `round`. So `round` does not descend, whether the function stands alone, in a tuple, or in a value whose type is a variable.
#[test]
fn what_a_callee_hands_a_function_does_not_cross_a_cast() {
    for (taken, applied, sort, equated, held, at, proved, handed) in [
        (
            "(Even(0)) -> False",
            "e(r)",
            "Prop",
            "Even(0)",
            "(X) -> False",
            "Even(2)",
            "k",
            "(b: Even(2)) => no",
        ),
        (
            "{(Even(0)) -> False, Nat}",
            "e.0(r)",
            "Prop",
            "Even(0)",
            "{(X) -> False, Nat}",
            "Even(2)",
            "k",
            "((b: Even(2)) => no, 0)",
        ),
        (
            "{(Even(0)) -> False, Nat}",
            "e.0(r)",
            "Type",
            "{(Even(0)) -> False, Nat}",
            "X",
            "{(Even(2)) -> False, Nat}",
            "Eq/cong((A: Prop) => {(A) -> False, Nat}, k)",
            "((b: Even(2)) => no, 0)",
        ),
    ] {
        let source = fill!(
            r#"
            use /std/{Eq, Nat, print}
            use /std/Bool/{False}

            induct Even: (Nat) -> pub Prop | zero(): (0) | step(@n: Nat, e: Even(n)): (n + 2) end

            def inner(h: Even(2), e: ${taken}) -> False => match h | step(r) => ${applied} end;
            def outer(X: ${sort}, k: Eq()(X, ${equated}), h: Even(2), e: ${held}) -> False =>
                match k | refl() => inner(h, e) end;
            def round(k: Eq()(Even(2), Even(0)), h: Even(2), no: False) -> False =>
                outer(${at}, ${proved}, h, ${handed});

            print("ok")
            "#,
            taken,
            applied,
            sort,
            equated,
            held,
            at,
            proved,
            handed,
        );
        control(&source, b"ok").loops(
            "/round",
            &[("(b: Even(2)) => no", "(b: Even(2)) => round(k, b, no)")],
        );
    }
}

/// The price of it where nothing is cast: `walk` descends on the proof it takes out, and handed the same proof through `apply` it is not shown to.
#[test]
fn a_proof_handed_through_a_callback_has_no_size() {
    control(
        r#"
        use /std/{Nat, print}
        use /std/Bool/{True}

        induct Even: (Nat) -> pub Prop | zero(): (0) | step(@n: Nat, e: Even(n)): (n + 2) end

        def apply(@n: Nat, e: Even(n), f: (Even(n)) -> True) -> True => f(e);
        def walk(@n: Nat, e: Even(n)) -> True =>
            match e | zero() => True/qed() | step(rest) => walk(rest) end;

        print("ok")
        "#,
        b"ok",
    )
    .loops("/walk", &[("walk(rest)", "apply(rest, (r) => walk(r))")]);
}

/// The proposition a constructor names need not be the one matched: two that hold one another descend through each other, and so does a derivation through the family that lists its premises, which is how a proof over a list of premises is written. Each loop hands back the proof it matched, rebuilt.
#[test]
fn a_recursion_goes_down_through_every_proposition_a_constructor_names() {
    control(
        r#"
        use /std/{Nat, print}
        use /std/Bool/{True}

        induct Even: (Nat) -> pub Prop | zero(): (0) | even(@n: Nat, o: Odd(n)): (n + 1) end
        induct Odd: (Nat) -> pub Prop | odd(@n: Nat, e: Even(n)): (n + 1) end

        def evens(@n: Nat, e: Even(n)) -> True =>
            match e | zero() => True/qed() | even(o) => odds(o) end;
        def odds(@n: Nat, o: Odd(n)) -> True => match o | odd(e) => evens(e) end;

        print("ok")
        "#,
        b"ok",
    )
    .loops("/odds", &[("evens(e) end", "odds(Odd/odd(e)) end")]);

    control(
        r#"
        use /std/{Nat, print}
        use /std/Bool/{True}

        induct Rule: (Nat) -> pub Prop
        | axiom(): (0)
        | infer(@n: Nat, all: Premises(n)): (n + 1)
        end
        induct Premises: (Nat) -> pub Prop
        | none(@n: Nat): (n)
        | also(@n: Nat, first: Rule(n), rest: Premises(n)): (n)
        end

        def sound(@n: Nat, r: Rule(n)) -> True =>
            match r | axiom() => True/qed() | infer(all) => every(all) end;
        def every(@n: Nat, p: Premises(n)) -> True =>
            match p
            | none() => True/qed()
            | also(first, rest) => match sound(first) | refl() => every(rest) end
            end;

        print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/sound",
        &[("every(all) end", "sound(Rule/infer(all)) end")],
    );
}

/// A number and a proof descend together, the one where the other is built anew: a size is kept of each apart.
#[test]
fn a_number_and_a_proof_descend_in_turn() {
    control(
        r#"
        use /std/{Nat, print}
        use /std/Bool/{True}

        induct Even: (Nat) -> pub Prop | zero(): (0) | step(@n: Nat, e: Even(n)): (n + 2) end

        def turns(n: Nat, @m: Nat, e: Even(m)) -> True =>
            match e
            | zero() => match n | 0 => True/qed() | k + 1 => turns(k, Even/step(Even/zero())) end
            | step(d) => turns(n, d)
            end;

        print("ok")
        "#,
        b"ok",
    )
    .loops("/turns", &[("turns(k, ", "turns(n, ")]);
}

/// A datum whose type waits on a case is a datum in each arm, and what is read out of it there is below it: `f` descends through `x` where nothing else gets smaller.
#[test]
fn a_datum_whose_type_waits_on_a_case_descends_in_the_arm() {
    control(
        r#"
        use /std/{Bool, Eq, Nat, print}

        def f(b: Bool, x: match b | true => {Nat, Nat} | false => Nat end) -> Nat =>
            match b
            | true => f(false, x.1)
            | false => match x | 0 => 0 | k + 1 => f(false, k) end
            end;
        def ends() -> Eq()(f(true, (1, 2)), 0) => Eq/refl();

        print("ok")
        "#,
        b"ok",
    );
}

/// A parameter's type is not worked out to tell a datum from a proof: `Small` would count down from a hundred million, and `hand` descends on `n` whatever `p` is.
#[test]
fn a_parameters_type_is_not_run_to_measure_it() {
    let hand = control(
        r#"
        use /std/{Nat, print}

        induct Yes: pub Prop | yes() end
        induct No: pub Prop end
        def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
        def Small(n: Nat) -> Prop => match slow(n) | 0 => Yes | _ + 1 => No end;
        def hand(n: Nat, p: Small(100000000)) -> Nat =>
            match n | 0 => 0 | k + 1 => hand(k, p) end;

        print("ok")
        "#,
        b"ok",
    );

    assert!(hand.refused_within(200_000).is_none());
}

/// A datum taken out of a proof is below no datum the proof came out of, whoever takes it out: a callee that hands it to a function, or a function a structure stores. `Held` and `Link` hold each other through an equation of propositions both of which hold, so `lift` goes round where either passed it on.
#[test]
fn a_datum_out_of_a_proof_does_not_cross_a_call_that_is_handed_the_proof() {
    for (members, no, looped) in [
        (
            "def open(q: Link, f: (Held(True)) -> False) -> False => match q | link(b) => f(b) end;
        def lift(X: Prop, e: Eq()(X, Link), k: Eq()(True, Link), d: Held(X), no: False) -> False =>
            match d | held(p) => match e | refl() => open(p, (b) => no) end end;",
            "(b) => no",
            "(b) => lift(True, k, k, b, no)",
        ),
        (
            "struct Reader: pub Type { get: (Link, False) -> False }
        def lift(X: Prop, e: Eq()(X, Link), k: Eq()(True, Link), d: Held(X), no: False) -> False =>
            match d | held(p) => match e | refl() => holder(k).get(p, no) end end;
        def holder(k: Eq()(True, Link)) -> Reader => Reader { get = lower(k) };
        def lower(k: Eq()(True, Link)) -> (Link, False) -> False =>
            (q, no) => match q | link(b) => no end;",
            "| link(b) => no end;",
            "| link(b) => lift(True, k, k, b, no) end;",
        ),
    ] {
        let source = fill!(
            r#"
        use /std/{Eq, print}
        use /std/Bool/{False, True}

        induct Held(A: Prop): pub Type | held(p: A) end
        induct Link: pub Prop | link(b: Held(True)) end
        ${members}

        print("ok")
        "#,
            members,
        );
        control(&source, b"ok").loops("/lift", &[(no, looped)]);
    }
}

/// A function takes its argument at the type its parameter is written at, which an equation in its body may move, and one applied where it stands does as one with a name: `h` proves `Deep(n)`, and `q: X` is taken apart as a proof of `Deep(n + 1)`. So `q` has no size, however it comes to stand for `h`: in one list of parameters or in two, at a type held in a pair, by a `let`, out of a datum taken apart where it is built, through a function a structure holds, and as a function that answers the proof. Nor has the proof carried by `Eq/subst`, or read out of a pair with its proposition.
#[test]
fn a_proof_handed_to_a_function_applied_on_the_spot_is_no_smaller_at_a_variable() {
    let deep =
        "induct Deep: (Nat) -> pub Prop | zero(): (0) | succ(@n: Nat, p: Deep(n)): (n + 1) end";
    let stepped = "k: (n: Nat) -> Eq()(Deep(n), Deep(n + 1)), n: Nat, h: Deep(n)";
    let branching =
        "induct Br: (Nat) -> pub Prop | tip(): (0) | br(@n: Nat, f: (Nat) -> Br(n)): (n + 1) end";
    let packed = format!(
        "{deep} induct Pack: pub Type | pack(n: Nat, X: Prop, q: X, e: Eq()(X, Deep(n + 1))) end"
    );
    let stored = format!(
        "{deep}
        struct Step: pub Type {{ go: (k: (n: Nat) -> Eq()(Deep(n), Deep(n + 1)), n: Nat, X: Prop, q: X, e: Eq()(X, Deep(n + 1)), no: False) -> False }}
        def steps: Step = Step {{ go = (k, n, X, q, e, no) => match e | refl() => match q | succ(p) => no end end }};"
    );
    let applying = format!(
        "{deep}
        def cast(X: Prop, Y: Prop, e: Eq()(X, Y), q: X, go: (Y) -> False) -> False =>
            match e | refl() => go(q) end;"
    );
    let member = format!(
        "{deep}
        def cast(k: (n: Nat) -> Eq()(Deep(n), Deep(n + 1)), X: Prop, q: X, n: Nat, e: Eq()(X, Deep(n + 1)), no: False) -> False =>
            match e | refl() => match q | succ(p) => no end end;"
    );
    let answered = format!(
        "{deep}
        def hold(k: (n: Nat) -> Eq()(Deep(n), Deep(n + 1)), X: Prop, n: Nat, e: Eq()(X, Deep(n + 1)), no: False) -> {{go: (X) -> False}} =>
            (go = (q: X) => match e | refl() => match q | succ(p) => no end end,);"
    );
    for (declared, parameters, body, handed) in [
        (
            deep,
            stepped,
            "((X: Prop, q: X, e: Eq()(X, Deep(n + 1))) => match e | refl() => match q | succ(p) => no end end)(Deep(n), h, k(n))",
            "fall(k, n, p, no)",
        ),
        (
            deep,
            stepped,
            "((X: Prop) => (q: X, e: Eq()(X, Deep(n + 1))) => match e | refl() => match q | succ(p) => no end end)(Deep(n))(h, k(n))",
            "fall(k, n, p, no)",
        ),
        (
            deep,
            stepped,
            "((r: {A: Prop, e: Eq()(A, Deep(n + 1))}, q: r.0) => match r.1 | refl() => match q | succ(p) => no end end)((Deep(n), k(n)), h)",
            "fall(k, n, p, no)",
        ),
        (
            deep,
            stepped,
            "let go: (X: Prop, q: X, e: Eq()(X, Deep(n + 1))) -> False = (X, q, e) => match e | refl() => match q | succ(p) => no end end; go(Deep(n), h, k(n))",
            "fall(k, n, p, no)",
        ),
        (
            branching,
            "k: (a: Nat, b: Nat) -> Eq()(Br(a), Br(b)), n: Nat, h: Br(n + 1)",
            "match h | br(f) => ((X: Prop, g: (Nat) -> X, e: Eq()(X, Br(n + 2))) => match e | refl() => match g(0) | br(f2) => no end end)(Br(n), f, k(n, n + 2)) end",
            "fall(k, n, f2(0), no)",
        ),
        (
            deep,
            stepped,
            "match Eq/subst((P: Prop) => P, k(n), h) | succ(p) => no end",
            "fall(k, n, p, no)",
        ),
        (
            deep,
            stepped,
            "((r: {A: Prop, a: A}, e: Eq()(r.0, Deep(n + 1))) => match e | refl() => match r.1 | succ(p) => no end end)((Deep(n), h), k(n))",
            "fall(k, n, p, no)",
        ),
        (
            packed.as_str(),
            stepped,
            "match Pack/pack(n, Deep(n), h, k(n)) | pack(m, X, q, e) => match e | refl() => match q | succ(p) => no end end end",
            "fall(k, m, p, no)",
        ),
        (
            stored.as_str(),
            stepped,
            "steps.go(k, n, Deep(n), h, k(n), no)",
            "fall(k, n, p, no)",
        ),
        (
            deep,
            stepped,
            "((q: Deep(n + 1)) => match q | succ(p) => no end)(match k(n) | refl() => h end)",
            "fall(k, n, p, no)",
        ),
        (
            applying.as_str(),
            stepped,
            "cast(Deep(n), Deep(n + 1), k(n), h, (q) => match q | succ(p) => no end)",
            "fall(k, n, p, no)",
        ),
        (
            member.as_str(),
            stepped,
            "cast(k, Deep(n), h, n, k(n), no)",
            "fall(k, n, p, no)",
        ),
        (
            answered.as_str(),
            stepped,
            "hold(k, Deep(n), n, k(n), no).go(h)",
            "fall(k, n, p, no)",
        ),
    ] {
        let source = fill!(
            r#"
        use /std/{Eq, Nat, print}
        use /std/Bool/{False}

        ${declared}

        def fall(${parameters}, no: False) -> False => ${body};

        print("ok")
        "#,
            declared,
            parameters,
            body,
        );
        control(&source, b"ok").loops("/fall", &[("=> no end", &format!("=> {handed} end"))]);
    }
}

/// An equation between two propositions, neither of them a variable, casts nothing in its arm: `h` proves `Deep(n)` there still, and a parameter written at `Deep(n + 1)` does not take it. Were it taken, the parameter would name the family `h` proves and keep its size.
#[test]
fn an_equation_between_two_families_casts_no_proof_in_its_arm() {
    control(
        r#"
        use /std/{Eq, Nat, print}
        use /std/Bool/{False}

        induct Deep: (Nat) -> pub Prop | zero(): (0) | succ(@n: Nat, p: Deep(n)): (n + 1) end

        def fall(k: (n: Nat) -> Eq()(Deep(n), Deep(n + 1)), n: Nat, h: Deep(n), no: False) -> False =>
            match k(n) | refl() => ((q: Deep(n)) => match q | zero() => no | succ(_p) => no end)(h) end;

        print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "((q: Deep(n)) => match q | zero() => no | succ(_p) => no end)",
        "((q: Deep(n + 1)) => match q | succ(p) => fall(k, n, p, no) end)",
    )])
    .by_elaborator_in("/fall", |error| {
        matches!(error, curios_elab::Error::TypeMismatch { .. })
    });
}

/// And it keeps the size of its argument where its type is written at what the argument proves, and at no variable an arm around it solved to that, whatever index it is written at: `r: Even(x)`, bound again beside the `x` an equation moves, which is the function a match on an equation is written as, and `g`, which answers such a proof. Each loop hands on the proof the match began with.
#[test]
fn a_proof_handed_to_a_function_applied_on_the_spot_is_as_small_at_its_own_proposition() {
    control(
        r#"
        use /std/{Eq, Nat, print}
        use /std/Bool/{True}

        induct Even: (Nat) -> pub Prop | zero(): (0) | step(@n: Nat, e: Even(n)): (n + 2) end

        def walk(@n: Nat, e: Even(n)) -> True =>
            match e
            | zero() => True/qed()
            | step(@m, rest) => ((x: Nat, same: Eq()(m, x), r: Even(x)) => match same | refl() => walk(r) end)(m, Eq/refl(), rest)
            end;

        print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/walk",
        &[
            ("Eq()(m, x)", "Eq()(m + 2, x)"),
            ("(m, Eq/refl(), rest)", "(m + 2, Eq/refl(), e)"),
        ],
    );

    control(
        r#"
        use /std/{Nat, print}
        use /std/Bool/{True}

        induct Br: (Nat) -> pub Prop | tip(): (0) | br(@n: Nat, f: (Nat) -> Br(n)): (n + 1) end

        def climb(@n: Nat, h: Br(n)) -> True =>
            match h
            | tip() => True/qed()
            | br(@m, f) => ((x: Nat, g: (Nat) -> Br(x)) => climb(g(0)))(m, f)
            end;

        print("ok")
        "#,
        b"ok",
    )
    .loops("/climb", &[("climb(g(0))", "climb(h)")]);

    control(
        r#"
        use /std/{Eq, Nat, print}
        use /std/Bool/{True}

        induct Even: (Nat) -> pub Prop | zero(): (0) | step(@n: Nat, e: Even(n)): (n + 2) end

        def walk(@n: Nat, e: Even(n)) -> True =>
            match e
            | zero() => True/qed()
            | step(@m, rest) => ((X: Prop, same: Eq()(X, Even(m))) => match same | refl() => ((r: Even(m)) => walk(@m, r))(rest) end)(Even(m), Eq/refl())
            end;

        print("ok")
        "#,
        b"ok",
    )
    .loops("/walk", &[("(r: Even(m))", "(r: X)")]);

    // An equation carried along an index, which an arm solves; a second function handed `r` inside the first, one of `Deep(x)` on both sides; and that function in the arm, `x` solved there.
    for body in [
        "match e | refl() => down(f, same, f(k), r) end",
        "((s: Deep(x)) => down(f, same, x, s))(r)",
        "match e | refl() => ((s: Deep(x)) => down(f, same, x, s))(r) end",
    ] {
        let source = fill!(
            r#"
            use /std/{Eq, Nat, print}
            use /std/Bool/{True}

            induct Deep: (Nat) -> pub Prop | zero(): (0) | succ(@n: Nat, p: Deep(n)): (n + 1) end

            def down(f: (Nat) -> Nat, same: (n: Nat) -> Eq()(f(n), n), n: Nat, h: Deep(n)) -> True =>
                match h | zero() => True/qed()
                | succ(@m, p) =>
                    ((k: Nat, x: Nat, e: Eq()(f(k), x), r: Deep(x)) => ${body})(m, m, same(m), p)
                end;

            print("ok")
            "#,
            body
        );
        control(&source, b"ok").loops(
            "/down",
            &[("(m, m, same(m), p)", "(m + 1, m + 1, same(m + 1), h)")],
        );
    }
}

/// A proof has no size at another instance of its family, however an arm makes its type read as one: through a `let`, a parameter's type a case computes, a function's domain, and a type names alone reach. Each of these goes to `False` from the assumption that two propositions which imply one another are equal, with no `False` in its scope, and the shared walk shows each to end.
#[test]
fn a_proof_taken_at_another_instance_has_no_size() {
    let answer = [("-> True", "-> False")];

    moved(
        &format!(
            "{HELD}{}",
            r#"
def fall(g: (Nat) -> Held, t: (z: Nat) -> it(g(z)), c: (q: Prop, q, m: Nat) -> Eq()(q, Deep(m)), x: Nat, y: Nat, s: Eq()(x, y), n: Nat, h: Deep(n)) -> True =>
    match g(x) | held(q) => match c(q, t(x), n) | refl() =>
        let r: it(g(x)) = h;
        match g(y) | held(w) => match c(w, t(y), n + 1) | refl() =>
            match s | refl() => match r | succ(p) => True/qed() end end end end end end;
"#
        ),
        &answer,
        "fall(g, t, c, x, x, Eq/refl(), n, p)",
    );
    moved(
        &format!(
            "{HELD}{}",
            r#"
def k(n: Nat) -> Held => Held/held(Deep(n));
def fall(c: (q: Prop, q, m: Nat) -> Eq()(q, Deep(m)), z: Nat, n: Nat, r: it(k(z))) -> True =>
    match k(z) | held(q) => match c(q, r, n + 1) | refl() => match r | succ(p) => True/qed() end end end;
"#
        ),
        &answer,
        "fall(c, n, n, p)",
    );
    moved(
        &format!(
            "{HELD}{}",
            r#"
def fall(g: (Nat) -> Held, c: (q: Prop, q, m: Nat) -> Eq()(q, Deep(m)), x: Nat, hx: it(g(x)), y: Nat, hy: it(g(y)), s: Eq()(x, y), n: Nat, h: Deep(n)) -> True =>
    match g(x) | held(q) => match c(q, hx, n) | refl() =>
        let r: it(g(x)) = h;
        match g(y) | held(w) => match c(w, hy, n + 1) | refl() => match s | refl() =>
            match r | succ(p) => True/qed() end end end end end end;
"#
        ),
        &answer,
        "fall(g, c, x, hx, x, hx, Eq/refl(), n, p)",
    );
    moved(
        &format!(
            "{HELD}{}",
            r#"
induct Never: pub Type end
induct Loop: (Nat) -> pub Prop | loop(@n: Nat, f: (Never) -> Loop(n)): (n) end
def fall(g: (Nat) -> Held, c: (q: Prop, q, r: Prop, r) -> Eq()(q, r), x: Nat, hx: it(g(x)), y: Nat, hy: it(g(y)), s: Eq()(x, y), n: Nat, h: Loop(n)) -> True =>
    match h | loop(f) => match g(x) | held(q) => match c(q, hx, (Never) -> Loop(n), f) | refl() =>
        let r: it(g(x)) = f;
        match g(y) | held(w) => match c(w, hy, ({}) -> Loop(n), (_) => h) | refl() => match s | refl() =>
            True/qed() end end end end end end;
"#
        ),
        &answer,
        "fall(g, c, x, hx, x, hx, Eq/refl(), n, r(()))",
    );
    moved(
        &format!(
            "{HELD}{}",
            r#"
def fall(g: (Nat) -> Held, c: (q: Prop, q, m: Nat) -> Eq()(q, Deep(m)), x: Nat, hx: it(g(x)), y: Nat, hy: it(g(y)), s: Eq()(x, y), n: Nat, h: Deep(n)) -> True =>
    match g(x) | held(q) => match c(q, hx, n) | refl() =>
        let r: it(g(x)) = h;
        match g(y) | held(w) => match c(w, hy, n + 1) | refl() => match s | refl() =>
            True/qed() end end end end end;
def lower(g: (Nat) -> Held, c: (q: Prop, q, m: Nat) -> Eq()(q, Deep(m)), x: Nat, hx: it(g(x)), y: Nat, hy: it(g(y)), s: Eq()(x, y), n: Nat, h: Deep(n + 1)) -> True =>
    match h | succ(p) => fall(g, c, x, hx, y, hy, s, n, p) end;
"#
        ),
        &[
            ("h: Deep(n)) -> True", "h: Deep(n)) -> False"),
            ("h: Deep(n + 1)) -> True", "h: Deep(n + 1)) -> False"),
        ],
        "lower(g, c, x, hx, x, hx, Eq/refl(), n, r)",
    );
}

/// A match on a second name of a proof moves the proof to no other instance: `hx` is `h` by an equation, and what `hx` is taken as in an arm is told of `hx` alone. The control hands on `hx` itself, which is a proof of what is asked.
#[test]
fn a_second_name_of_a_proof_takes_it_at_no_other_instance() {
    let handed = "lower(g, c, x, hx, y, hy, s, n, hx)";

    control(
        &format!(
            "{DEEP}{HELD}{}\nprint(\"ok\")",
            r#"
induct Same(P: Prop, p: P): (P) -> pub Type | same(): (p) end
def equal(P: Prop, p: P, q: P) -> Same(P, p)(q) => Same/same();
def fall(g: (Nat) -> Held, c: (q: Prop, q, m: Nat) -> Eq()(q, Deep(m)), x: Nat, hx: it(g(x)), y: Nat, hy: it(g(y)), s: Eq()(x, y), n: Nat, h: Deep(n)) -> True =>
    match g(x) | held(q) => match c(q, hx, n) | refl() => match equal(Deep(n), h, hx) | same() =>
        match g(y) | held(w) => match c(w, hy, n + 1) | refl() => match s | refl() =>
            lower(g, c, x, hx, y, hy, s, n, hx) end end end end end end;
def lower(g: (Nat) -> Held, c: (q: Prop, q, m: Nat) -> Eq()(q, Deep(m)), x: Nat, hx: it(g(x)), y: Nat, hy: it(g(y)), s: Eq()(x, y), n: Nat, h: Deep(n + 1)) -> True =>
    match h | succ(p) => True/qed() end;
"#
        ),
        b"ok",
    )
    .refused(&[(
        handed,
        "match hx | succ(_) => lower(g, c, x, hx, y, hy, s, n, h) end",
    )])
    .by_elaborator_in("/fall", |error| {
        matches!(error, curios_elab::Error::TypeMismatch { .. })
    });
}

/// What an arm says of a field moves no proof to another instance. `q.0` is one row by `e`, and `q` holds another by `d`: a field is solved once, as a variable is, and the equation of the two rows it leaves is of two types, which nothing takes apart, so the proof handed over is of the instance it was declared at and the elaborator refuses it. Each is taken where nothing is handed over.
#[test]
fn an_equation_on_a_field_takes_a_proof_at_no_other_instance() {
    for (program, call) in [
        (
            r#"
induct Never: pub Type end
induct Loop: (Nat) -> pub Prop | loop(@n: Nat, f: (Never) -> Loop(n)): (n) end
def Bare(n: Nat) -> ({}) -> Prop => (_) => (Never) -> Loop(n);
def Full(n: Nat) -> ({}) -> Prop => (_) => ({}) -> Loop(n);
def fall(j: (n: Nat) -> Eq()((Never) -> Loop(n), ({}) -> Loop(n)), n: Nat, h: Loop(n)) -> True =>
    match h | loop(f) =>
        ((q: {({}) -> Prop, Nat}, e: Eq()(q.0, Full(n)), d: Eq()(q, (Bare(n), 0)), g: Bare(n)(())) =>
            match e | refl() => match d | refl() => True/qed() end end)(
            (Bare(n), 0), Eq/cong((P: Prop) => (_: {}) => P, j(n)), Eq/refl(), f)
    end;
"#,
            "fall(j, n, g(()))",
        ),
        (
            r#"
def fall(j: (n: Nat) -> Eq()(Deep(n), Deep(n + 1)), n: Nat, h: Row(n + 1)(())) -> True =>
    match h | succ(p) =>
        ((q: {({}) -> Prop, Nat}, e: Eq()(q.0, Row(n)), d: Eq()(q, (Row(n + 1), 0))) =>
            match e | refl() => match d | refl() => True/qed() end end)(
            (Row(n + 1), 0), Eq/sym(Eq/cong((P: Prop) => (_: {}) => P, j(n))), Eq/refl())
    end;
"#,
            "fall(j, n, p)",
        ),
    ] {
        control(&format!("{DEEP}{program}\nprint(\"ok\")"), b"ok")
            .refused(&[("True/qed()", call)])
            .by_elaborator_in("/fall", |error| {
                matches!(
                    error,
                    curios_elab::Error::TypeMismatch { .. }
                        | curios_elab::Error::NotATupleType { .. }
                )
            });
    }
}

/// The refusal names the proof, the instance its size is of and the one it is taken at, as its author can write them, and is the program's to mend: `r`, at a type definitions alone reach, whose head an arm equates with another. A sum is told as one whatever premise the recursion takes, and `next(n)`, which names no witness, as it is written and not as the sum it comes to.
#[test]
fn a_proof_taken_at_another_instance_is_told_with_both() {
    for (premise, index, less) in [
        ("", "n + 1", "n"),
        ("use /std/Show(Nat), ", "n + 1", "n"),
        ("", "next(n)", "n"),
        ("", "next(n + 1)", "n + 1"),
        ("", "next(n) + 1", "next(n)"),
        ("", "n + 1 + 1", "n + 1"),
    ] {
        let report = error(&format!(
            "{DEEP}{HELD}{}",
            fill!(
                r#"
def next(n: Nat) -> Nat => n + 1;
def fall(${premise}g: (Nat) -> Held, c: (q: Prop, q, n: Nat) -> Eq()(q, Deep(n)), d: (q: Prop, q, n: Nat) -> Eq()(q, Deep(${index})), x: Nat, hx: it(g(x)), y: Nat, hy: it(g(y)), s: Eq()(x, y), n: Nat, h: Deep(n)) -> False =>
    match g(x) | held(q) => match c(q, hx, n) | refl() =>
        let r: it(g(x)) = h;
        match g(y) | held(w) => match d(w, hy, n) | refl() => match s | refl() =>
            match r | succ(p) => fall(g, c, d, x, hx, x, hx, Eq/refl(), ${less}, p) end end end end end end;
print("ok")"#,
                premise,
                index,
                less
            )
        ));

        assert!(
            report.starts_with(&format!(
                "certifier refusal\n│  refused: `/fall`\n│  `r` has a size as a proof of `Deep(n)`\n│  here it is taken as a proof of `Deep({index})`\n│  so nothing shows that this recursion ends\n│  match `r`, and hand it on, as a proof of `Deep(n)`\n│\n"
            )) && !report.contains(DEFECT_LINE),
            "{premise}{index}: {report}"
        );
    }
}

/// Nor is an operator inside a value an index holds: it is evaluated where it stands, and all around it is as its author wrote it.
#[test]
fn a_refusal_tells_an_operator_inside_an_index_as_one() {
    let report = error(&format!(
        "{HELD}{}",
        r#"
use /std/{Nat, Eq, print}
use /std/Bool/{False}
induct Deep: ({Nat, Nat}) -> pub Prop | zero(): ((0, 0)) | succ(@n: Nat, p: Deep((n, 0))): ((n + 1, 0)) end
def fall(g: (Nat) -> Held, c: (q: Prop, q, n: Nat) -> Eq()(q, Deep((n, 0))), d: (q: Prop, q, n: Nat) -> Eq()(q, Deep((n + 1, 0))), x: Nat, hx: it(g(x)), y: Nat, hy: it(g(y)), s: Eq()(x, y), n: Nat, h: Deep((n, 0))) -> False =>
    match g(x) | held(q) => match c(q, hx, n) | refl() =>
        let r: it(g(x)) = h;
        match g(y) | held(w) => match d(w, hy, n) | refl() => match s | refl() =>
            match r | succ(p) => fall(g, c, d, x, hx, x, hx, Eq/refl(), n, p) end end end end end end;
print("ok")"#
    ));

    assert!(
        report.starts_with("certifier refusal\n")
            && report.contains("here it is taken as a proof of `Deep((n + 1, 0))`\n")
            && !report.contains(DEFECT_LINE),
        "{report}"
    );
}

/// An operator is told as one wherever it stands: beside another that holds it, and reached through a superclass of the witness that is named.
#[test]
fn a_refusal_tells_an_operator_beside_another_and_through_a_superclass() {
    for (declared, at, told) in [
        (
            r#"
induct Deep: (Nat, Nat) -> pub Prop | zero(): (0, 0) | succ(@n: Nat, @m: Nat, p: Deep(n, n)): (n + 1, m) end
def Up(n: Nat) -> Prop => Deep(n + 1, n + 1 + 1);
"#,
            "Deep(n, n)",
            "Deep(n + 1, n + 1 + 1)",
        ),
        (
            r#"
induct Deep: (Nat) -> pub Prop | zero(): (0) | succ(@n: Nat, p: Deep(n)): (n + 1) end
concept Count(A: Type): Type { count(a: A) -> Nat, }
concept Grow(A: Type): Type { use Count(A), more(a: A) -> A, }
satisfy Count(Nat) { count(n) => n + 1, }
satisfy Grow(Nat) { more(n) => n, }
def Up(@A: Type, use Grow(A), a: A) -> Prop => Deep(Count/count(a));
"#,
            "Deep(n)",
            "Deep(n + 1)",
        ),
    ] {
        let report = error(&format!(
            "{HELD}{}",
            fill!(
                r#"
use /std/{Nat, Eq, print}
use /std/Bool/{False}
${declared}
def fall(g: (Nat) -> Held, c: (q: Prop, q, n: Nat) -> Eq()(q, ${at}), d: (q: Prop, q, n: Nat) -> Eq()(q, Up(n)), x: Nat, hx: it(g(x)), y: Nat, hy: it(g(y)), s: Eq()(x, y), n: Nat, h: ${at}) -> False =>
    match g(x) | held(q) => match c(q, hx, n) | refl() =>
        let r: it(g(x)) = h;
        match g(y) | held(w) => match d(w, hy, n) | refl() => match s | refl() =>
            match r | succ(p) => fall(g, c, d, x, hx, x, hx, Eq/refl(), n, p) end end end end end end;
print("ok")"#,
                declared,
                at,
            )
        ));

        assert!(
            report.starts_with("certifier refusal\n")
                && report.contains(&format!("here it is taken as a proof of `{told}`\n"))
                && !report.contains(DEFECT_LINE),
            "{report}"
        );
    }
}

/// A payload at a parameter has no size at any instance, the declaration naming nothing there: `wrap(a: A)` hands out a proof of `T(n)`, taken here for one of `T(n + 1)`.
#[test]
fn a_payload_at_a_parameter_has_no_size_at_any_instance() {
    control(
        r#"
        use /std/{Eq, Nat, print}
        use /std/Bool/{True}

        induct Wrap(A: Prop): pub Prop | wrap(a: A) end
        induct T: (Nat) -> pub Prop | z(): (0) | t(@n: Nat, w: Wrap(T(n))): (n + 1) end
        induct Held: pub Type | held(it: Prop) end
        def it(h: Held) -> Prop => match h | held(p) => p end;
        def fall(g: (Nat) -> Held, c: (q: Prop, q, m: Nat) -> Eq()(q, T(m)), x: Nat, hx: it(g(x)), y: Nat, hy: it(g(y)), s: Eq()(x, y), n: Nat, h: T(n + 1)) -> True =>
            match h | t(w) => match g(x) | held(q) => match c(q, hx, n) | refl() =>
                let v: Wrap(it(g(x))) = w;
                match g(y) | held(u) => match c(u, hy, n + 1) | refl() => match s | refl() =>
                    match v | wrap(a) => True/qed() end end end end end end end;

        print("ok")
        "#,
        b"ok",
    )
    .loops("/fall", &[("True/qed()", "fall(g, c, x, hx, x, hx, Eq/refl(), n, a)")]);
}

/// Nor is an arm of it left out for what an outer match took it as: `h` is taken as `succ`, and `r`, the same proof at another instance, as `zero`, whose arm hands `h` on as it came.
#[test]
fn an_arm_of_a_proof_taken_at_another_instance_makes_its_calls() {
    control(
        &format!(
            "{DEEP}{HELD}{}",
            r#"
def fall(g: (Nat) -> Held, c: (q: Prop, q, m: Nat) -> Eq()(q, Deep(m)), x: Nat, hx: it(g(x)), y: Nat, hy: it(g(y)), s: Eq()(x, y), n: Nat, h: Deep(n + 1)) -> True =>
    let k: Deep(n + 1) = h;
    match h | succ(_) => match g(x) | held(q) => match c(q, hx, n + 1) | refl() =>
        let r: it(g(x)) = h;
        match g(y) | held(w) => match c(w, hy, 0) | refl() => match s | refl() =>
            match r | zero() => True/qed() end end end end end end end;
print("ok")"#
        ),
        b"ok",
    )
    .loops("/fall", &[("True/qed()", "fall(g, c, x, hx, x, hx, Eq/refl(), n, k)")]);
}

/// And it keeps its size at its own instance, however the type is written and whatever says that the two are one: at a parameter and at a `let` by another name, at a type a case computes that no arm moves, at an index an equation solves, and at one whose hidden proof is another.
#[test]
fn a_proof_keeps_its_size_at_the_instance_it_proves() {
    for (parameter, matched) in [
        ("Low(n)", "match h"),
        ("Deep(n)", "let r: Low(n) = h; match r"),
        ("it(k(n))", "match h"),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, print}
            use /std/Bool/{True}

            induct Deep: (Nat) -> pub Prop | zero(): (0) | succ(@n: Nat, p: Deep(n)): (n + 1) end
            induct Held: pub Type | held(it: Prop) end
            def it(h: Held) -> Prop => match h | held(p) => p end;
            def k(n: Nat) -> Held => Held/held(Deep(n));
            def Low(n: Nat) -> Prop => Deep(n);
            def down(n: Nat, h: ${parameter}) -> True =>
                ${matched} | zero() => True/qed() | succ(@m, p) => down(m, p) end;

            print("ok")
            "#,
            parameter,
            matched,
        );
        control(&source, b"ok").loops("/down", &[("down(m, p)", "down(n, h)")]);
    }

    control(
        r#"
        use /std/{Eq, Nat, print}
        use /std/Bool/{True}

        induct Deep: (Nat) -> pub Prop | zero(): (0) | succ(@n: Nat, p: Deep(n)): (n + 1) end
        induct Twin(n: Nat): pub Type | twin(k: Nat, e: Eq()(k, n)) end
        def down(t: (n: Nat) -> Twin(n), n: Nat, h: Deep(n)) -> True =>
            match h | zero() => True/qed()
            | succ(@m, p) => match t(m) | twin(k, e) => match e | refl() => down(t, k, p) end end end;

        print("ok")
        "#,
        b"ok",
    )
    .loops("/down", &[("down(t, k, p)", "down(t, n, h)")]);

    control(
        r#"
        use /std/{Nat, print}

        induct Steps: (Nat, Nat) -> pub Prop
        | done(@a: Nat): (a, 0)
        | step(@a: Nat, @b: Nat, @ok: Nat/NonZero(b), rest: Steps(b, a % b)): (a, b)
        end
        induct Reach: (Nat, Nat) -> pub Prop
        | here(@a: Nat): (a, 0)
        | there(@a: Nat, @b: Nat, @ok: Nat/NonZero(b), rest: Reach(b, a % b)): (a, b)
        end
        def walk(a: Nat, b: Nat, s: Steps(a, b)) -> Reach(a, b) =>
            match b | 0 => Reach/here()
            | c + 1 => match s | step(rest) => Reach/there(walk(c + 1, a % (c + 1), rest)) end end;

        print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "Reach/there(walk(c + 1, a % (c + 1), rest))",
        "walk(a, c + 1, s)",
    )])
    .for_no_value("/walk");
}

/// What a match shows of another value through an index is no size of it: `Step(s, m)` says that `s` is `N/suc(m)`, and `Step/step(m)` is a `Step(m, m)` besides, two proofs of `N` being one. Taken for a size, `m` would be below `s` and the round would go down for ever.
#[test]
fn a_proof_an_index_takes_apart_has_no_size() {
    control(
        r#"
        use /std/{print}
        use /std/Bool/{False}

        induct N: pub Prop | zero() | suc(n: N) end
        induct Step: (N, N) -> pub Type | step(n: N): (N/suc(n), n) end

        def fall(s: N, m: N, k: Step(s, m), no: False) -> False =>
            match k | step(_n) => no end;

        print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/fall",
        &[("=> no end", "=> fall(m, m, Step/step(m), no) end")],
    );

    // Beneath a datum the index holds: `T/base(p)` is a value of `T` at `p` as at `N/suc(p)`, and `s`, which the case shows to be the one, is not larger than the other.
    control(
        r#"
        use /std/{print}
        use /std/Bool/{False}

        induct N: pub Prop | zero() | suc(n: N) end
        struct Sq: pub Type { n: N }
        induct T: (Sq) -> pub Type | base(p: N): (Sq { n = N/suc(p) }) end

        def fall(s: Sq, t: T(s), no: False) -> False =>
            match t | base(_p) => no end;

        print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/fall",
        &[(
            "base(_p) => no end",
            "base(p) => fall(Sq { n = p }, T/base(p), no) end",
        )],
    );
}
