//! An arm on an equation reads its right side for its left: what the goal of `refl()` names where no variable is solved, what stays as it was written, and where the match is left as it is.

use {super::test_support::*, curios_elab::Error};

/// A family of data over a `Nat`, which no program of these opens but by its index.
const VEC: &str = r#"
        use /std/{Nat, Eq}

        induct Vec(T: Type): (n: Nat) -> Type
        | nil(): (0)
        | cons(@n: Nat, head: T, tail: Vec(T)(n)): (n + 1)
        end
"#;

/// `program` behind [`VEC`], printing `ok` at its end.
fn over_vec(program: &str) -> String {
    format!("{VEC}{program}\n        /std/print(\"ok\")\n")
}

// Between two stuck terms the goal is asked at the left one, so what is one term on both sides is proved. The refusal matches an equation between two other terms, which moves nothing the goal names.
#[test]
fn the_goal_names_the_left_side_where_it_named_the_right() {
    control(
        r#"
        use /std/{Nat, Eq}

        def goal(f: (Nat) -> Nat, g: (Nat) -> Nat, h: (Nat) -> Nat, n: Nat, e: Eq()(f(n), g(n))) -> Eq()(h(f(n)), h(g(n))) =>
            match e | refl() => Eq/refl() end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("e: Eq()(f(n), g(n))", "e: Eq()(f(n), h(n))")])
    .by_elaborator_in("/goal", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A `let` whose pattern is the equation's constructor reads what follows it as the arm's body, one inside another, and so does a match on two equations at once. The second equation of `chain` ends where the first begins, so its goal is moved twice. The refusal takes the two the other way round, the goal naming the first's right side only once the second has moved it.
#[test]
fn an_equation_after_another_moves_the_goal_the_first_left() {
    control(
        r#"
        use /std/{Nat, Eq}

        def together(f: (Nat) -> Nat, g: (Nat) -> Nat, h: (Nat, Nat) -> Nat, a: Nat, b: Nat, p: Eq()(f(a), g(a)), q: Eq()(f(b), g(b))) -> Eq()(h(f(a), f(b)), h(g(a), g(b))) =>
            match (p, q) | (refl(), refl()) => Eq/refl() end;

        def chain(f: (Nat) -> Nat, g: (Nat) -> Nat, k: (Nat) -> Nat, h: (Nat) -> Nat, n: Nat, p: Eq()(f(n), g(n)), q: Eq()(g(n), k(n))) -> Eq()(h(f(n)), h(k(n))) =>
            let refl() = q;
            let refl() = p;
            Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("let refl() = q;", "let refl() = the_first;"),
        ("let refl() = p;", "let refl() = q;"),
        ("let refl() = the_first;", "let refl() = p;"),
    ])
    .by_elaborator_in("/chain", |error| matches!(error, Error::TypeMismatch { .. }));
}

// The goal moves at data as at a proof, and no local does: `v` fits where it stands at the left side. Handed at the right side, which the goal of the arm no longer names, it is refused, the match having nothing to give it.
#[test]
fn a_local_keeps_the_side_it_was_given_at() {
    control(
        &over_vec(
            r#"
        def moved(f: (Nat) -> Nat, g: (Nat) -> Nat, n: Nat, e: Eq()(f(n), g(n)), v: Vec(Nat)(f(n))) -> Vec(Nat)(g(n)) =>
            match e | refl() => v end;
"#,
        ),
        b"ok",
    )
    .refused(&[("v: Vec(Nat)(f(n))", "v: Vec(Nat)(g(n))")])
    .by_elaborator_in("/moved", |error| matches!(error, Error::TypeMismatch { .. }));
}

// Where the left side is a variable the right one holds, the goal's right side reads the variable, which would otherwise be solved at a value that grows. Turned round, the right side is the variable, and the case solves it as it solves any: the goal's `n` reads `f(n)`.
#[test]
fn a_side_that_holds_the_other_is_read_as_it() {
    control(
        r#"
        use /std/{Nat, Eq}

        def grown(f: (Nat) -> Nat, h: (Nat) -> Nat, n: Nat, e: Eq()(n, f(n))) -> Eq()(h(n), h(f(n))) =>
            match e | refl() => Eq/refl() end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("e: Eq()(n, f(n))", "e: Eq()(f(n), n)")])
    .by_elaborator_in("/grown", |error| matches!(error, Error::TypeMismatch { .. }));
}

// The goal is asked at `m + 1` as induction writes it and the equation stands at `m + 1` as the source does, a call of `+`'s method under a stuck `g`: two spellings conversion holds one, so the goal is moved. The refusal moves it along the equation at `m`.
#[test]
fn a_side_is_found_where_the_goal_spells_it_otherwise() {
    control(
        &over_vec(
            r#"
        def each(f: (Nat) -> Nat, g: (Nat) -> Nat, same: (n: Nat) -> Eq()(f(n), g(n)), make: (n: Nat) -> Vec(Nat)(f(n)), n: Nat) -> Vec(Nat)(g(n)) =>
            match n
            | 0 =>
                let refl() = same(0);
                make(0)
            | m + 1 =>
                let refl() = same(m + 1);
                make(m + 1)
            end;
"#,
        ),
        b"ok",
    )
    .refused(&[("let refl() = same(m + 1);", "let refl() = same(m);")])
    .by_elaborator_in("/each", |error| matches!(error, Error::TypeMismatch { .. }));
}

// The recursion's descent is read through the function the match is the body of, at data as at a proof. The loop calls it where it does not descend, handed `held` so that what it answers has a value.
#[test]
fn a_recursive_call_in_the_arm_descends_as_it_is_written() {
    control(
        &over_vec(
            r#"
        def walk(f: (Nat) -> Nat, g: (Nat) -> Nat, same: (n: Nat) -> Eq()(f(n), g(n)), step: (n: Nat, v: Vec(Nat)(g(n))) -> Vec(Nat)(f(n + 1)), first: Vec(Nat)(f(0)), n: Nat) -> Vec(Nat)(g(n)) =>
            match n
            | 0 =>
                let refl() = same(0);
                first
            | m + 1 =>
                let refl() = same(m + 1);
                step(m, walk(f, g, same, step, first, m))
            end;

        def proved(f: (Nat) -> Nat, g: (Nat) -> Nat, same: (n: Nat) -> Eq()(f(n), g(n)), P: (Nat) -> Prop, held: (n: Nat) -> P(g(n)), step: (n: Nat, k: Nat, p: P(g(k))) -> P(f(n + 1)), first: P(f(0)), n: Nat) -> P(g(n)) =>
            match n
            | 0 =>
                let refl() = same(0);
                first
            | m + 1 =>
                let refl() = same(m + 1);
                step(m, m, proved(f, g, same, P, held, step, first, m))
            end;
"#,
        ),
        b"ok",
    )
    .loops("/proved", &[(
        "step(m, m, proved(f, g, same, P, held, step, first, m))",
        "step(m, m + 1, proved(f, g, same, P, held, step, first, m + 1))",
    )]);
}

// A proof the goal holds whose type names the right side, `there`, is at no type once the side has moved, so it is bound again beside it. `nested` holds one whose type holds another, a window of a window, and each is bound behind the one its type names. The refusal matches an equation that moves nothing.
#[test]
fn a_proof_the_goal_holds_is_bound_again_beside_the_side() {
    control(
        r#"
        use /std/{Bytes, Eq, Nat}
        use /std/Bool/{Holds}

        def windowed(b: Bytes, c: Bytes, f: (Bytes) -> Bytes, n: Nat, e: Eq()(f(b), f(c)), here: Holds(n <= Bytes/length(f(b))), there: Holds(n <= Bytes/length(f(c)))) -> Eq()(Bytes/slice(f(b), 0, n, @here), Bytes/slice(f(c), 0, n, @there)) =>
            let refl() = e;
            Eq/refl();

        def nested(
            b: Bytes,
            c: Bytes,
            f: (Bytes) -> Bytes,
            n: Nat,
            k: Nat,
            e: Eq()(f(b), f(c)),
            here: Holds(n <= Bytes/length(f(b))),
            there: Holds(n <= Bytes/length(f(c))),
            within: Holds(k <= Bytes/length(Bytes/slice(f(b), 0, n, @here))),
            beside: Holds(k <= Bytes/length(Bytes/slice(f(c), 0, n, @there))),
        ) -> Eq()(Bytes/slice(Bytes/slice(f(b), 0, n, @here), 0, k, @within), Bytes/slice(Bytes/slice(f(c), 0, n, @there), 0, k, @beside)) =>
            let refl() = e;
            Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "e: Eq()(f(b), f(c)), here",
        "e: Eq()(f(b), f(f(c))), here",
    )])
    .by_elaborator_in("/windowed", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A proof the goal holds in an arm of its own is one there alone: that `f(y)` is not zero, by the case of the goal's guard. It stays in its arm, where the guard is moved with it. The refusal matches an equation that moves nothing.
#[test]
fn a_proof_that_rests_on_an_arm_of_the_goal_stays_in_it() {
    control(
        r#"
        use /std/{Bool, Eq, Nat}
        use /std/Bool/{Holds}

        def carry(f: (Nat) -> Nat, x: Nat, y: Nat, e: Eq()(f(x), f(y)), h: Holds(match f(x) != 0 | true => 10 / f(x) > 1 | false => false end)) -> Holds(match f(y) != 0 | true => 10 / f(y) > 1 | false => false end) =>
            match e | refl() => h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("e: Eq()(f(x), f(y))", "e: Eq()(f(x), f(f(y)))")])
    .by_elaborator_in("/carry", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A proof under a binder of the goal's is bound again as one that stands outside is, whether the goal holds it there alone or beside. One whose proposition names the binder, `low`'s, stays under it, where it proves the proposition moved as well. The refusal matches an equation that moves nothing.
#[test]
fn a_proof_under_a_binder_of_the_goal_is_bound_again() {
    control(
        r#"
        use /std/{Eq, List, Nat}
        use /std/Bool/{Holds}

        def at(k: Nat, xs: List(Nat), i: Nat, @_: Holds(i < List/length(xs))) -> Nat => k + i;
        def low(n: Nat, @_: Holds(0 <= n)) -> Nat => n;

        def alone(P: ((Nat) -> Nat) -> Prop, f: (Nat) -> Nat, xs: List(Nat), x: Nat, y: Nat, e: Eq()(f(x), f(y))) -> Nat =>
            match f(x) < List/length(xs) | false => 0 | true =>
            match f(y) < List/length(xs) | false => 0 | true =>
                let _carry: (P((k) => at(k, xs, f(x)))) -> P((k) => at(k, xs, f(y))) =
                    (h) => match e | refl() => h end;
                1
            end end;

        def beside(P: (Nat, (Nat) -> Nat) -> Prop, f: (Nat) -> Nat, xs: List(Nat), x: Nat, y: Nat, e: Eq()(f(x), f(y))) -> Nat =>
            match f(x) < List/length(xs) | false => 0 | true =>
            match f(y) < List/length(xs) | false => 0 | true =>
                let _carry: (P(at(0, xs, f(x)), (k) => at(k, xs, f(x)))) -> P(at(0, xs, f(y)), (k) => at(k, xs, f(y))) =
                    (h) => match e | refl() => h end;
                1
            end end;

        def named(P: ((Nat) -> Nat) -> Prop, f: (Nat) -> Nat, x: Nat, y: Nat, e: Eq()(f(x), f(y)), h: P((k) => low(k + f(x)))) -> P((k) => low(k + f(y))) =>
            match e | refl() => h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "alone(P: ((Nat) -> Nat) -> Prop, f: (Nat) -> Nat, xs: List(Nat), x: Nat, y: Nat, e: Eq()(f(x), f(y)))",
        "alone(P: ((Nat) -> Nat) -> Prop, f: (Nat) -> Nat, xs: List(Nat), x: Nat, y: Nat, e: Eq()(f(x), f(f(y))))",
    )])
    .by_elaborator_in("/alone", |error| matches!(error, Error::TypeMismatch { .. }));
}

// Each guard proves its bound by one term, so two proofs of the goal are told apart by what their places state, and each is bound again at its own. The refusal matches an equation that moves nothing.
#[test]
fn two_proofs_of_one_term_are_each_bound_again_at_their_own_proposition() {
    control(
        r#"
        use /std/{Eq, List, Nat}

        def same(f: (Nat) -> Nat, xs: List(Nat), ys: List(Nat), x: Nat, y: Nat, e: Eq()(f(x), f(y))) -> Nat =>
            match f(x) < List/length(xs) | false => 0 | true =>
            match f(x) < List/length(ys) | false => 0 | true =>
            match f(y) < List/length(xs) | false => 0 | true =>
            match f(y) < List/length(ys) | false => 0 | true =>
                let _carry: (Eq()(List/get(xs, f(x)) + List/get(ys, f(x)), 3)) -> Eq()(List/get(xs, f(y)) + List/get(ys, f(y)), 3) =
                    (h) => match e | refl() => h end;
                1
            end end end end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("e: Eq()(f(x), f(y))", "e: Eq()(f(x), f(f(y)))")])
    .by_elaborator_in("/same", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A transport standing in the goal along the matched proof computes in the arm, the proof standing there for one at the side moved. The refusal claims it of another value.
#[test]
fn a_transport_the_goal_holds_computes_in_the_arm() {
    control(
        &over_vec(
            r#"
        def there(f: (Nat) -> Nat, g: (Nat) -> Nat, n: Nat, e: Eq()(f(n), g(n)), v: Vec(Nat)(f(n)), w: Vec(Nat)(f(n)), P: (m: Nat, w: Vec(Nat)(m)) -> Prop, p: P(f(n), v)) -> P(g(n), Eq/subst(Vec(Nat), e, v)) =>
            match e | refl() => p end;
"#,
        ),
        b"ok",
    )
    .refused(&[("p: P(f(n), v)", "p: P(f(n), w)")])
    .by_elaborator_in("/there", |error| matches!(error, Error::TypeMismatch { .. }));
}

// The side is found under a match on a polymorphic call whatever a line above has joined: the match on `size(xs)` answers `a`, a call of it at an instance of its own, so `f(a)` is the goal's `f(k + 1)`. The refusals state the goal at another number.
#[test]
fn a_side_is_found_at_any_instance_of_the_call_a_match_is_on() {
    let moved = control(
        r#"
        use /std/{Nat, List, Eq}

        def size(@A: Type, xs: List(A)) -> Nat => List/fold(xs, 0, (_, n) => n + 1);

        def moved(f: (Nat) -> Nat, Q: (Nat) -> Prop, h: (n: Nat) -> Eq()(0, f(n)), q: Q(0), xs: List(Nat)) -> Nat =>
            match size(xs)
            | 0 => 0
            | k + 1 =>
                let a = size(xs);
                let e: Eq()(0, f(a)) = h(a);
                let _told: Q(f(k + 1)) = match e | refl() => q end;
                1
            end;

        /std/print("ok")
        "#,
        b"ok",
    );
    let joined = "let _: Eq()(a, k + 1) = Eq/refl(); let e";
    moved.edited(&[("let e", joined)], b"ok");
    for above in ["let e", joined] {
        moved
            .refused(&[("let e", above), ("Q(f(k + 1))", "Q(f(k + 2))")])
            .by_elaborator_in("/moved", |error| {
                matches!(error, Error::TypeMismatch { .. })
            });
    }
}

// The right side is read as the left whatever the two are, a literal among them. The refusal turns the equation round, after which the goal's `f(n)` is the literal and its literal stands.
#[test]
fn a_literal_side_is_read_as_the_other() {
    control(
        r#"
        use /std/{Nat, Eq}

        def literal(f: (Nat) -> Nat, n: Nat, P: (Nat) -> Prop, e: Eq()(f(n), 3), p: P(f(n))) -> P(3) =>
            match e | refl() => p end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("e: Eq()(f(n), 3)", "e: Eq()(3, f(n))")])
    .by_elaborator_in("/literal", |error| matches!(error, Error::TypeMismatch { .. }));
}

// What the case solves without the function it solves still: the equation of the first components solves `k`, which a function of the pair would leave unsolved, so the match stands as it was and the equation of the second components teaches nothing, as the refusal asks of it.
#[test]
fn a_variable_the_case_solves_is_solved_still() {
    control(
        r#"
        use /std/{Nat, Eq}

        def paired(f: (Nat) -> Nat, g: (Nat) -> Nat, R: ({Nat, Nat}) -> Type, n: Nat, k: Nat, e: Eq()((n, f(n)), (k, g(k))), d: R((k, g(n)))) -> R((k, g(k))) =>
            match e | refl() => d end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("d: R((k, g(n)))", "d: R((k, f(n)))")])
    .by_elaborator_in("/paired", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A goal restated at a variable that is no type there, `v` standing at `g(n)` alone, is left as it was and the arm checked at it. The refusal hands the arm what the moved goal would have taken.
#[test]
fn a_goal_that_is_no_type_once_moved_stands_as_it_was() {
    control(
        &over_vec(
            r#"
        def standing(f: (Nat) -> Nat, g: (Nat) -> Nat, n: Nat, e: Eq()(f(n), g(n)), v: Vec(Nat)(g(n)), w: Vec(Nat)(f(n)), P: (m: Nat, w: Vec(Nat)(m)) -> Prop, p: P(g(n), v)) -> P(g(n), v) =>
            match e | refl() => p end;
"#,
        ),
        b"ok",
    )
    .refused(&[("p: P(g(n), v)", "p: P(f(n), w)")])
    .by_elaborator_in("/standing", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A goal nothing states is the type its arm answers, so there is none to move. The refusal states it, at the side the arm's answer is not at once the goal has moved.
#[test]
fn a_goal_the_arm_decides_is_the_arms() {
    control(
        &over_vec(
            r#"
        def decided(f: (Nat) -> Nat, g: (Nat) -> Nat, n: Nat, e: Eq()(f(n), g(n)), v: Vec(Nat)(g(n))) -> Vec(Nat)(g(n)) =>
            let kept = match e | refl() => v end;
            kept;
"#,
        ),
        b"ok",
    )
    .refused(&[("let kept =", "let kept: Vec(Nat)(g(n)) =")])
    .by_elaborator_in("/decided", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A row that a binder of its own puts under several cases of another column is typed once, by a walk of its own. Where the match's first dispatch is the equation's, that walk shares it, so the row reads the goal it moved, the proof bound again there the one each leaf of the tree holds. Behind that column the equation is another dispatch at each case, so the row's goal stands as it was, while a row alone to take its case reads the goal moved whatever the rows after it write. The refusal asks the row typed once for what the one before it answers.
#[test]
fn a_row_typed_once_reads_the_goal_its_first_case_moved() {
    control(
        r#"
        use /std/{Bytes, Eq, Nat}
        use /std/Bool/{Holds}

        induct Three: Type | a() | b() | c() end

        def rows(t: Three, b: Bytes, c: Bytes, f: (Bytes) -> Bytes, n: Nat, e: Eq()(f(b), f(c)), here: Holds(n <= Bytes/length(f(b))), there: Holds(n <= Bytes/length(f(c)))) -> Eq()(Bytes/slice(f(b), 0, n, @here), Bytes/slice(f(c), 0, n, @there)) =>
            match (e, t)
            | (refl(), a()) => Eq/refl()
            | (refl(), _) => Eq/refl()
            end;

        def behind(t: Three, f: (Nat) -> Nat, g: (Nat) -> Nat, n: Nat, P: (Nat) -> Prop, e: Eq()(f(n), g(n)), p: P(f(n)), q: P(g(n))) -> P(g(n)) =>
            match (t, e)
            | (a(), refl()) => p
            | (_, refl()) => q
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("| (_, refl()) => q", "| (_, refl()) => p")])
    .by_elaborator_in("/behind", |error| matches!(error, Error::TypeMismatch { .. }));
}

// Two locals an arm knows each by a value that holds it are two: `a` stands for `node(f(a))` and `c` for `node(f(c))`, so `a` against `c` comes back to itself, which holds nothing. The program runs, with `a` one deep and `c` two. `need` is written with the proof of `c` and not with that of `a`, which stands first. A lambda's written parameter type is held to the expected one and kept in no term, so the elaborator alone refuses `Box(c)` there.
#[test]
fn two_values_that_each_hold_themselves_are_not_one() {
    let control = control(
        r#"
        use /std/{Nat, Bool, Eq}
        use /std/Bool/{Holds}

        induct Tree: Type | leaf() | node(Tree) end
        induct Box(t: Tree): Type | box() end

        def size(t: Tree) -> Nat =>
            match t | leaf() => 0 | node(k) => match k | leaf() => 1 | node(_) => 2 end end;
        def child(t: Tree) -> Tree => match t | leaf() => Tree/leaf() | node(k) => k end;
        def tag(@t: Tree, _: Box(t)) -> Nat => size(t);
        def need(t: Tree, q: (Tree) -> Bool, @_: Holds(q(t))) -> Nat => 10;

        def late(f: (Tree) -> Tree, r: {Tree, Tree}, s: {Tree, Tree}, a: Tree, b: Tree, c: Tree, h: (k: Tree, _: Eq()(r.0, Tree/node(k))) -> Eq()(k, f(a)), i: (k: Tree, _: Eq()(s.0, Tree/node(k))) -> Eq()(k, f(c)), d: Eq()(r, (a, b)), e: Eq()(s, (c, b)), x: Box(a), q: (Tree) -> Bool, u: Holds(q(a)), v: Holds(q(c))) -> Nat =>
            match r.0
            | leaf() => 0
            | node(k) => match s.0
                | leaf() => 0
                | node(j) =>
                    let refl() = h(k, Eq/refl());
                    let refl() = i(j, Eq/refl());
                    let refl() = d;
                    let refl() = e;
                    let g: (Box(a)) -> Nat = (z: Box(a)) => tag(z);
                    need(c, q) + g(x)
                end
            end;

        def one: Tree = Tree/node(Tree/leaf());
        def two: Tree = Tree/node(one);
        def below(k: Tree, t: Tree, e: Eq()(t, Tree/node(k))) -> Eq()(k, child(t)) =>
            match e | refl() => Eq/refl() end;

        /std/print(Nat/to_str(late(child, (one, Tree/leaf()), (two, Tree/leaf()), one, Tree/leaf(), two, (k, e) => below(k, one, e), (k, e) => below(k, two, e), Eq/refl(), Eq/refl(), Box/box(), (_) => true, Bool/True/qed(), Bool/True/qed())))
        "#,
        b"11",
    );

    for edit in [
        ("(z: Box(a))", "(z: Box(c))"),
        ("(z: Box(a))", "(z: Box(b))"),
        ("need(c, q)", "let _: Eq()(a, c) = Eq/refl(); need(c, q)"),
    ] {
        control
            .refused(&[edit])
            .by_elaborator_in("/late", |error| matches!(error, Error::TypeMismatch { .. }));
    }
}
