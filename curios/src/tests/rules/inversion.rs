//! Index inversion as one problem: what an arm learns from its index equations, solved in order over one set of flexible variables, and what it may not learn.

use {
    super::test_support::*, crate::test_support::*, curios_common::fill, curios_elab::Error,
    std::iter,
};

// A variable forced twice is one equation between its two forcings. `refl()` forces its binder at `some(x)` and at `some(y)`, and the second, read through the first, is `some(y) ~ some(x)`, which injectivity takes apart, refining `y` to `x`. The refusal claims `y + 1`, which that solution does not give.
#[test]
fn a_variable_forced_twice_is_one_equation_between_its_forcings() {
    control(
        r#"
        use /std/{Nat, Eq, Option}

        def injective(@x: Nat, @y: Nat, e: Eq()(Option/some(x), Option/some(y))) -> Eq()(x, y) =>
            match e | refl() => Eq/refl() end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("-> Eq()(x, y) =>", "-> Eq()(x, y + 1) =>")])
    .by_elaborator_in("/injective", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// An outer variable forced twice is one equation too, and the binders its two forcings name are as flexible as it is. `n` is refined to `z + 1`, so the second position is `z + 1 ~ w + 1`, which refines `z` to `w`: neither pass of a unifier that solved binders and outer variables apart could, since the equation needs the binders flexible where `n` is solved. The refusal claims `w + 1`.
#[test]
fn an_outer_variable_forced_twice_refines_the_binders_its_forcings_name() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct Two: (Nat, Nat) -> Type
        | mk(z: Nat, w: Nat): (z + 1, w + 1)
        end

        def same(@n: Nat, t: Two(n, n)) -> Nat =>
            match t
            | mk(z, w) =>
                let _: Eq()(z, w) = Eq/refl();
                z
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("let _: Eq()(z, w) =", "let _: Eq()(z, w + 1) =")])
    .by_elaborator_in("/same", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A free monoid cancels a generator: `[h, ..l] ~ [x, ..l']` holds exactly where `h = x` and `l = l'`, so the `here` arm learns its head. The `there` arm learns nothing of the kind, its element being another, and the refusal claims it does.
#[test]
fn a_cons_index_is_taken_apart_at_its_known_element() {
    control(
        r#"
        use /std/{Eq, List}
        use /std/List/{Member}

        def head_is(
            @T: Type,
            @x: T,
            @h: T,
            @l: List(T),
            m: Member()(x, [h, ..l]),
            otherwise: Eq()(x, h),
        ) -> Eq()(x, h) =>
            match m
            | here() => Eq/refl()
            | there(_) => otherwise
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("| there(_) => otherwise", "| there(_) => Eq/refl()")])
    .by_elaborator_in("/head_is", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// Two words solve nothing where neither starts with a known element: `[..x, ..a] ~ [..y, ..b]` says neither `x = y` nor `a = b`, `[1]` before `[2, 3]` being one with `[1, 2]` before `[3]`. The control cancels a known element at the head of each and learns both, of a list and of bytes.
#[test]
fn a_word_with_no_known_element_at_its_head_is_not_taken_apart() {
    for (named, element, word, open) in [
        ("Nat, List", "Nat", "List(Nat)", "["),
        ("Byte, Bytes", "Byte", "Bytes", "0x["),
    ] {
        for (left, right) in [("x", "y"), ("a", "b")] {
            control(
                &fill!(
                    r#"
        use /std/{Eq, ${named}}

        def learned(@x: ${element}, @y: ${element}, @a: ${word}, @b: ${word}, e: Eq()(${open}x, ..a], ${open}y, ..b])) -> Eq()(${left}, ${right}) =>
            match e | refl() => Eq/refl() end;

        /std/print("ok")
        "#,
                    named,
                    element,
                    word,
                    open,
                    left,
                    right
                ),
                b"ok",
            )
            .refused(&[
                (
                    &fill!("@x: ${element}, @y: ${element}", element),
                    &fill!("@x: ${word}, @y: ${word}", word),
                ),
                (
                    &fill!("${open}x, ..a], ${open}y, ..b]", open),
                    &fill!("${open}..x, ..a], ${open}..y, ..b]", open),
                ),
            ])
            .by_elaborator_in("/learned", |error| {
                matches!(error, Error::TypeMismatch { .. })
            });
        }
    }
}

// An equation that stands undecided does not take its siblings with it. `f(a) ~ f(z)` holds of an opaque `f` whatever `a` and `z` are, so it decides nothing, while `n ~ z` beside it in the same tuple refines `n`. The refusal claims what only the undecided component could say.
#[test]
fn an_undecided_component_leaves_its_siblings_solved() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct Paired(f: (Nat) -> Nat): ({Nat, Nat}) -> Type
        | mk(z: Nat): ((z, f(z)))
        end

        def second(@f: (Nat) -> Nat, @a: Nat, @n: Nat, p: Paired(f)((n, f(a)))) -> Nat =>
            match p
            | mk(z) =>
                let _: Eq()(z, n) = Eq/refl();
                z
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("let _: Eq()(z, n) =", "let _: Eq()(z, a) =")])
    .by_elaborator_in("/second", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A binder forced to a projection is solved to it: no arm refines an index to a binder before the arm's own equations are solved, so a projection at the top of a position is a value like any other. The refusal claims the other field.
#[test]
fn a_binder_forced_to_a_projection_is_solved_to_it() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct Single: (Nat) -> Type
        | mk(z: Nat): (z)
        end

        def first(p: {Nat, Nat}, s: Single(p.0)) -> Nat =>
            match s
            | mk(z) =>
                let _: Eq()(z, p.0) = Eq/refl();
                z
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("let _: Eq()(z, p.0) =", "let _: Eq()(z, p.1) =")])
    .by_elaborator_in("/first", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A solution may not reach its own variable through what an arm in force refined. The arm `node(t)` refines the key `p.0` to `node(t)`, and the inner case forces `t ~ node(p.0)`: solved, `t` would stand for a value whose key reads back to `t`, a cycle the certifier meets by name. The occurs check closes the value's locals under the refinements in force, so `t` stays unsolved; read through the key, `t ~ node(node(t))` is a cycle, so the case is one no value reaches, the arm is checked as written, and the claim that would need the solution is refused.
#[test]
fn a_solution_does_not_reach_its_variable_through_a_refined_projection() {
    control(
        r#"
        use /std/{Eq}

        pub induct Tree: pub Type
        | leaf()
        | node(Tree)
        end

        pub induct Box(m: Tree): (Tree) -> pub Type
        | mk(): (Tree/node(m))
        end

        pub def g(p: {Tree, Tree}, b: (t: Tree) -> Box(p.0)(t)) -> Tree =>
            match p.0
            | leaf() => Tree/leaf()
            | node(t) => match b(t) | mk() => let _: Eq()(t, t) = Eq/refl(); t end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("let _: Eq()(t, t) =", "let _: Eq()(t, Tree/node(p.0)) =")])
    .by_elaborator_in("/g", |error| matches!(error, Error::TypeMismatch { .. }));
}

// The same cycle through a stuck application an arm refined, `f(p)`: its key names `f` and `p`, which the value `node(f(p))` names, so the refinement's value joins what the value reaches.
#[test]
fn a_solution_does_not_reach_its_variable_through_a_refined_application() {
    control(
        r#"
        use /std/{Eq}

        pub induct Tree: pub Type
        | leaf()
        | node(Tree)
        end

        pub induct Box(m: Tree): (Tree) -> pub Type
        | mk(): (Tree/node(m))
        end

        pub def g(f: (Tree) -> Tree, p: Tree, b: (t: Tree) -> Box(f(p))(t)) -> Tree =>
            match f(p)
            | leaf() => Tree/leaf()
            | node(t) => match b(t) | mk() => let _: Eq()(t, t) = Eq/refl(); t end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("let _: Eq()(t, t) =", "let _: Eq()(t, Tree/node(f(p))) =")])
    .by_elaborator_in("/g", |error| matches!(error, Error::TypeMismatch { .. }));
}

// The same cycle through a variable an arm refined: the outer arm solves `z := [1, ..m]`, and the inner one meets `[2, ..z]`, which the certifier reads as `[2, 1, ..m]`. Posed as the certifier reads it, the inner equations refine `m` to the binder `w` and then meet `[2, 1, ..w] ~ w`, which `w` reaches through `m` and which is a cycle, so the case is one no value reaches and its arm is checked as written.
#[test]
fn a_solution_does_not_reach_its_variable_through_a_refined_variable() {
    control(
        r#"
        use /std/{Eq, List, Nat}

        induct Box(m: List(Nat)): (List(Nat)) -> Type
        | mk(z: List(Nat), e: Eq()(m, [2, ..z])): (z)
        end

        def g(m: List(Nat), b: Box(m)([1, ..m])) -> Nat =>
            match b
            | mk(_, e) => match e | refl() => 0 end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "| refl() => 0",
        "| refl() => let _: Eq()(m, [2, 1, ..m]) = Eq/refl(); 0",
    )])
    .by_elaborator_in("/g", |error| matches!(error, Error::TypeMismatch { .. }));
}

// Two sums are taken apart by the successors both have and by no law. In `low`, `m + 2 ~ n + 2` solves `m`, so the arm's `P(n)` is `P(m)`; in `by_equation` the index is a variable, and that the two sums are one only where `n` is `m` is an equation the author proves beside the match. The refusal puts a variable where the literal stood: `m + k ~ n + k` decides nothing, though no other `n` meets it.
#[test]
fn an_equation_of_two_sums_is_decided_by_no_law() {
    control(
        r#"
        use /std/{Nat, Eq, prove}

        induct At(k: Nat): (i: Nat) -> Type
        | at(n: Nat): (n + k)
        end

        induct Above: (i: Nat) -> Type
        | above(n: Nat, k: Nat): (n + 2)
        end

        def low(k: Nat, m: Nat, P: (Nat) -> Type, v: Above(m + 2), f: (n: Nat) -> P(n)) -> P(m) =>
            match v | above(n, _) => f(n) end;

        def by_equation(k: Nat, m: Nat, P: (Nat) -> Type, v: At(k)(m + k), f: (n: Nat) -> P(n)) -> P(m) =>
            at_variable(k, m, P, m + k, v, Eq/refl(), f);

        def at_variable(
            k: Nat,
            m: Nat,
            P: (Nat) -> Type,
            i: Nat,
            v: At(k)(i),
            same: Eq()(i, m + k),
            f: (n: Nat) -> P(n),
        ) -> P(m) =>
            match v | at(n) => Eq/subst(P, prove(@Eq()(n, m)), f(n)) end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("| above(n: Nat, k: Nat): (n + 2)", "| above(n: Nat, k: Nat): (n + k)"),
        ("v: Above(m + 2)", "v: Above(m + k)"),
    ])
    .by_elaborator_in("/low", |error| matches!(error, Error::TypeMismatch { .. }));
}

// No natural is a successor of itself, which the prover reads off the equation left standing, so the match needs no arm. The refusal forces `n` to itself, which is reachable.
#[test]
fn a_natural_met_against_its_own_successor_is_impossible() {
    control(
        r#"
        use /std/{Nat, Eq}

        def never(@n: Nat, e: Eq()(n, n + 1)) -> Nat => match e end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("e: Eq()(n, n + 1)", "e: Eq()(n, n)")])
    .by_elaborator_in("/never", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// A list that spells out an element and holds `l` as a stretch is longer than `l`, and the elaborator hands the prover their two lengths. The refusal puts a stretch of unknown length in the element's place, which may be empty.
#[test]
fn a_list_met_against_a_longer_list_holding_it_is_impossible() {
    control(
        r#"
        use /std/{Nat, Eq, List, Bytes}

        def never(@l: List(Nat), @m: List(Nat), e: Eq()(l, [1, ..l])) -> Nat => match e end;
        def bytes(@b: Bytes, e: Eq()(b, 0x[1, ..b])) -> Nat => match e end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("e: Eq()(l, [1, ..l])", "e: Eq()(l, [..m, ..l])")])
    .by_elaborator_in("/never", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// A value met inside itself is a value like any other to both checkers, so its arm is asked for: that no finite value is its own proper part is a theorem of its family, which a `size` proves, and no rule. Under a constructor, a structure's literal, a tuple, a field of a structure, and two structures each inside the other. The way out is the same in each, the sizes of the two sides, which no number makes one. Each refusal leaves out the arm the size excuses.
#[test]
fn a_value_met_inside_itself_is_refuted_by_its_size_and_by_no_rule() {
    let declared = r#"
        use /std/{Nat, Eq}

        struct S(A: Type): Type { q: Nat, t: A }
        induct T: Type | leaf() | two(T, T) | node(S(T)) | pair({T, Nat}) end

        def size(t: T) -> Nat =>
            match t
            | leaf() => 0
            | two(l, r) => size(l) + size(r) + 1
            | node(s) => size(s.t) + 1
            | pair(p) => size(p.0) + 1
            end;
    "#;
    for (sized, bare) in [
        (
            "def never(t: T, e: Eq()(t, T/two(t, t))) -> Nat => match Eq/cong(size, e) end;",
            "def never(t: T, e: Eq()(t, T/two(t, t))) -> Nat => match e end;",
        ),
        (
            "def never(s: S(T), e: Eq()(s, S { q = 0, t = T/node(s) })) -> Nat => match Eq/cong((r: S(T)) => size(r.t), e) end;",
            "def never(s: S(T), e: Eq()(s, S { q = 0, t = T/node(s) })) -> Nat => match e end;",
        ),
        (
            "def never(p: {T, Nat}, e: Eq()(p, (T/pair(p), 1))) -> Nat => match Eq/cong((r: {T, Nat}) => size(r.0), e) end;",
            "def never(p: {T, Nat}, e: Eq()(p, (T/pair(p), 1))) -> Nat => match e end;",
        ),
        (
            "def never(s: S(T), e: Eq()(s.t, T/node(s))) -> Nat => match Eq/cong(size, e) end;",
            "def never(s: S(T), e: Eq()(s.t, T/node(s))) -> Nat => match e end;",
        ),
        (
            "def never(a: S(T), b: S(T), h: Eq()(a.t, T/node(b)), k: Eq()(b.t, T/node(a))) -> Nat => let m = Eq/cong(size, h); match Eq/cong(size, k) end;",
            "def never(a: S(T), b: S(T), h: Eq()(a.t, T/node(b)), k: Eq()(b.t, T/node(a))) -> Nat => match h | refl() => match k end end;",
        ),
    ] {
        control(&format!("{declared}\n{sized}\n/std/print(\"ok\")"), b"ok")
            .refused(&[(sized, bare)])
            .by_elaborator_in("/never", |error| {
                matches!(error, Error::MatrixUncovered { .. })
            });
    }
}

// A proposition's constructor breaks the chain: irrelevance makes `wrap(p)` one value with `p`, so the case is reachable and its arm is owed. The refusal leaves it out.
#[test]
fn a_proof_met_against_a_constructor_holding_it_is_reachable() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct Wrap: Prop
        | wrap(Wrap)
        end

        def owed(@p: Wrap, e: Eq()(p, Wrap/wrap(p))) -> Nat => match e | refl() => 0 end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("match e | refl() => 0 end", "match e end")])
    .by_elaborator_in("/owed", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// A proof is met in no cycle, whatever it is written as: a pair that holds `h`, as a tuple, a structure's literal or a constructor's value, is one value with `h` wherever their propositions are one, and so is one that holds a field that is a proof. So each arm is owed, as it is where the propositions stand alone. Excused, `tuple` answers `False` to whoever holds that two propositions that imply one another are one. Each refusal leaves an arm out.
#[test]
fn a_proof_met_against_a_pair_of_proofs_holding_it_is_reachable() {
    let program = control(
        r#"
        use /std/{Nat, Eq}

        induct Both(A: Prop, B: Prop): pub Prop
        | both(left: A, right: B)
        end

        struct Pair(A: Prop, B: Prop): pub Prop { left: A, right: B }

        def pack(A: Prop, a: A) -> {A: Prop, a: A} => (A, a);

        def tuple(P: Prop, h: P, e: Eq()(pack(P, h), pack({P, P}, (h, h)))) -> Nat =>
            match e | refl() => 1 end;

        def record(
            P: Prop,
            h: P,
            e: Eq()(pack(P, h), pack(Pair(P, P), Pair { left = h, right = h })),
        ) -> Nat =>
            match e | refl() => 2 end;

        def family(P: Prop, h: P, e: Eq()(pack(P, h), pack(Both(P, P), Both/both(h, h)))) -> Nat =>
            match e | refl() => 3 end;

        def field(p: {A: Prop, a: A}, e: Eq()(pack(p.0, p.1), pack({p.0, p.0}, (p.1, p.1)))) -> Nat =>
            match e | refl() => 4 end;

        def types(P: Prop, e: Eq()(P, {P, P})) -> Nat =>
            match e | refl() => 5 end;

        /std/print("ok")
        "#,
        b"ok",
    );
    for (at, arm) in [
        ("/tuple", "| refl() => 1 "),
        ("/record", "| refl() => 2 "),
        ("/family", "| refl() => 3 "),
        ("/field", "| refl() => 4 "),
        ("/types", "| refl() => 5 "),
    ] {
        program
            .refused(&[(arm, "")])
            .by_elaborator_in(at, |error| matches!(error, Error::MatrixUncovered { .. }));
    }
}

// Two functions over types that agree on the smaller ones are not one. `C/c` sees a function at the types below `C`, so `h` and `i` say that `g` and `k` agree there, and the control takes that out of them at `Nat`. The refusal has the matches say it at `C`, the type of `x`, which is no such type: with it accepted, function extensionality would be refuted. `g` is cut down by a lambda whose type parameter comes first, comes second, is a function into a type and is named by a definition, as a field of a pair, and as an element of a list, which reduction reduces with the list.
#[test]
fn two_functions_that_agree_on_the_smaller_types_are_not_one() {
    type Cut = fn(&str) -> String;
    const FIRST: Cut = |of| fill!("(A) => ${of}(A)", of);
    const SECOND: Cut = |of| fill!("(n, A) => ${of}(n, A)", of);
    const PART: Cut = |of| fill!("((A) => ${of}.0(A), ${of}.1)", of);
    const LISTED: Cut = |of| fill!("[(A) => ${of}(A)]", of);

    let whole = "at(1, f)";
    let element = "match f | [] => 0 | [f, .._] => at(1, f) end";
    for (function, asked, cut, held, taken) in [
        ("(A: Type) -> Nat", "q(X)", FIRST, "(A: Type) -> Nat", whole),
        (
            "(n: Nat, A: Type) -> Nat",
            "q(0, X)",
            SECOND,
            "(n: Nat, A: Type) -> Nat",
            whole,
        ),
        (
            "(A: (Nat) -> Type) -> Nat",
            "q((_) => X)",
            FIRST,
            "(A: (Nat) -> Type) -> Nat",
            whole,
        ),
        ("Over(0)", "q(X)", FIRST, "Over(0)", whole),
        (
            "{(A: Type) -> Nat, Nat}",
            "q.0(X)",
            PART,
            "{(A: Type) -> Nat, Nat}",
            whole,
        ),
        (
            "(A: Type) -> Nat",
            "q(X)",
            LISTED,
            "List((A: Type) -> Nat)",
            element,
        ),
    ] {
        let [g, k] = ["g", "k"].map(cut);
        control(
            &fill!(
                r#"
                use /std/{Nat, Eq, List}

                def Over(_: Nat) -> Type => (A: Type) -> Nat;
                induct C: Type | c(f: ${held}) end
                def at(@X: Type, _: X, q: ${function}) -> Nat => ${asked};

                def agree(
                    g: ${function},
                    k: ${function},
                    x: C,
                    h: Eq()(x, C/c(${g})),
                    i: Eq()(x, C/c(${k})),
                ) -> Eq()(at(1, g), at(1, k)) =>
                    let _ = [g, k];
                    let _ = at(x, g);
                    let first = (z: C) => match z | c(f) => ${taken} end;
                    Eq/trans(Eq/sym(Eq/cong(first, h)), Eq/cong(first, i));

                /std/print("ok")
                "#,
                held,
                function,
                asked,
                g,
                k,
                taken,
            ),
            b"ok",
        )
        .refused(&[
            (
                "-> Eq()(at(1, g), at(1, k)) =>",
                "-> Eq()(at(x, g), at(x, k)) =>",
            ),
            (
                "Eq/trans(Eq/sym(Eq/cong(first, h)), Eq/cong(first, i));",
                "match h | refl() => match i | refl() => Eq/refl() end end;",
            ),
        ])
        .by_elaborator_in("/agree", |error| {
            matches!(error, Error::TypeMismatch { .. })
        });
    }
}

// The same through a loop, which names no local: an arm on `far(1)` says what `pick(far(1))` is, so the lambda that forwards to it is `g` cut down there, and is no more `g` than one that names it.
#[test]
fn a_function_an_arm_finds_behind_a_loop_is_not_the_one_cut_down_from_it() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct C: Type | c(f: (A: Type) -> Nat) end
        induct D: Type | d(f: (A: Type) -> Nat) end
        def at(@X: Type, _: X, q: (A: Type) -> Nat) -> Nat => q(X);
        def pick(s: D) -> (A: Type) -> Nat => match s | d(f) => f end;
        def far(n: Nat) -> D => match n | 0 => D/d((_) => 0) | k + 1 => far(k + 1) end;
        def near(n: Nat) -> D => match n | 0 => D/d((_) => 0) | k + 1 => near(k + 1) end;

        def agree(x: C) -> Nat =>
            match far(1) | d(g) => match near(1) | d(k) =>
                let _ = (
                    h: Eq()((x, g, k), (C/c((A) => pick(far(1))(A)), g, k)),
                    i: Eq()((x, g, k), (C/c((A) => pick(near(1))(A)), g, k)),
                ) =>
                    match h | refl() => match i | refl() =>
                        let _: Eq()(at(x, g), at(x, g)) = Eq/refl();
                        0
                    end end;
                0
            end end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Eq()(at(x, g), at(x, g))", "Eq()(at(x, g), at(x, k))")])
    .by_elaborator_in("/agree", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// An equation of a function over the smaller types says nothing of the function it was cut from: `i` and `h` make `pick(a)` nought on the types below `p`'s own, and no more. `p.0` stands for the lambda once `p` is known, by itself, in a tuple, under a function or in a list, and conversion, asked whether the term beside it is that one, would compare the two at the term's type.
#[test]
fn an_equation_of_a_function_cut_down_answers_for_no_other() {
    for [held, stands, cut, read, claimed] in [
        [
            "(A: Type) -> Nat",
            "(A) => 0",
            "(A) => pick(a)(A)",
            "pick(a)",
            "0",
        ],
        [
            "{(A: Type) -> Nat, Nat}",
            "((A) => 0, 0)",
            "((A) => pick(a)(A), 0)",
            "first((pick(a), 0))",
            "0",
        ],
        [
            "(n: Nat) -> (A: Type) -> Nat",
            "(_) => (_) => 0",
            "(_) => (A) => pick(a)(A)",
            "still(a)(0)",
            "0",
        ],
        [
            "List((A: Type) -> Nat)",
            "[(A) => 0]",
            "[(A) => pick(a)(A)]",
            "front([pick(a)])",
            "0",
        ],
        // One recursion at two levels, which its spine holds one: its levels are its domain's alone.
        [
            "(A: Type) -> Nat",
            "(A) => pick(a)(A)",
            "walk(m)",
            "walk(m)",
            "at(p, pick(a))",
        ],
    ] {
        // The lambda as it forwards, and with `+ 0`, which no step of reduction takes for `pick(a)`.
        let forwards = "=> pick(a)(A)";
        for cut in iter::once(cut.to_string()).chain(
            cut.contains(forwards)
                .then(|| cut.replace(forwards, "=> pick(a)(A) + 0")),
        ) {
            control(
                &fill!(
                    r#"
                    use /std/{Nat, List, Eq}

                    induct D: Type | d(f: (A: Type) -> Nat) end
                    def pick(s: D) -> (A: Type) -> Nat => match s | d(f) => f end;
                    def first(q: {(A: Type) -> Nat, Nat}) -> (A: Type) -> Nat => q.0;
                    def still(s: D) -> (n: Nat) -> (A: Type) -> Nat => (_) => pick(s);
                    def front(l: List((A: Type) -> Nat)) -> (A: Type) -> Nat =>
                        match l | [] => (_) => 1 | [f, .._] => f end;
                    def walk(m: Nat) -> (A: Type) -> Nat =>
                        (A) => match m | 0 => 0 | k + 1 => walk(k)(A) end;
                    def at(@X: Type, _: X, q: (A: Type) -> Nat) -> Nat => q(X);

                    def answered(
                        a: D,
                        m: Nat,
                        p: {${held}, Nat},
                        i: Eq()(p.0, ${stands}),
                        h: Eq()(p, (${cut}, 0)),
                    ) -> Eq()(at(p, ${read}), at(p, ${read})) =>
                        match i | refl() => match h | refl() => Eq/refl() end end;

                    /std/print("ok")
                    "#,
                    held,
                    stands,
                    cut,
                    read
                ),
                b"ok",
            )
            .refused(&[(
                &fill!("Eq()(at(p, ${read}), at(p, ${read}))", read),
                &fill!("Eq()(at(p, ${read}), ${claimed})", read, claimed),
            )])
            .by_elaborator_in("/answered", |error| {
                matches!(error, Error::TypeMismatch { .. })
            });
        }
    }
}

// `cut` is over the smaller types by what `low(s)` is alone. Where the arm on `i` is the outer one, `p.0` is spelled with what `low(s)` is not yet in view, and the lambda is `pick(a)` no more for that: the domain it states is not known to be no type.
#[test]
fn a_function_whose_domain_a_later_arm_says_is_a_type_is_not_the_one_cut_down() {
    for [outer, inner] in [
        ["i | refl()", "low(s) | true"],
        ["low(s) | true", "i | refl()"],
    ] {
        let rest = |arm: &str| match arm.starts_with("low") {
            true => " | false => 0",
            false => "",
        };
        control(
            &fill!(
                r#"
                use /std/{Nat, Bool, Eq}

                induct D: Type | d(f: (A: Type) -> Nat) end
                def pick(s: D) -> (A: Type) -> Nat => match s | d(f) => f end;
                def at(@X: Type, _: X, q: (A: Type) -> Nat) -> Nat => q(X);
                def low(n: Nat) -> Bool => match n | 0 => true | _k + 1 => false end;
                def T(b: Bool) -> Type => match b | true => Type | false => Nat end;

                def agree(
                    a: D,
                    b: D,
                    s: Nat,
                    p: {(A: Type) -> Nat, Nat},
                    i: Eq()(p.0, (A) => pick(b)(A)),
                ) -> Nat =>
                    match ${outer} => match ${inner} =>
                        let cut = (A: T(low(s))) => pick(a)(A);
                        let _ = (h: Eq()(p, (cut, 0))) => match h | refl() =>
                            let _: Eq()(at(p, pick(a)), at(p, pick(a))) = Eq/refl();
                            0
                        end;
                        0
                    ${inner_rest} end ${outer_rest} end;

                /std/print("ok")
                "#,
                outer,
                inner,
                inner_rest = rest(inner),
                outer_rest = rest(outer)
            ),
            b"ok",
        )
        .refused(&[(
            "Eq()(at(p, pick(a)), at(p, pick(a)))",
            "Eq()(at(p, pick(a)), at(p, pick(b)))",
        )])
        .by_elaborator_in("/agree", |error| {
            matches!(error, Error::TypeMismatch { .. })
        });
    }
}

// A function of the case's own type is solved to the one it is cut down from as it is written, a lambda of that type, whichever side it stands on and by an index as by an equation, though `g` ranges over a level above, a declared function as a variable. Two of one type are one.
#[test]
fn a_function_is_solved_to_what_it_was_cut_down_from() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct C: Type | c(f: (A: Type, a: A) -> A) end
        induct D: ((A: Type, a: A) -> A) -> Type | d(f: (A: Type, a: A) -> A): (f) end

        def right(
            f: (A: Type, a: A) -> A,
            g: (A: Type, a: A) -> A,
            h: Eq()(C/c(f), C/c((A, a) => g(A, a))),
        ) -> Eq()(f(Nat, 1), g(Nat, 1)) =>
            let _ = g(C, C/c(f));
            match h | refl() => Eq/refl() end;

        def left(
            f: (A: Type, a: A) -> A,
            g: (A: Type, a: A) -> A,
            h: Eq()(C/c((A, a) => g(A, a)), C/c(f)),
        ) -> Eq()(f(Nat, 1), g(Nat, 1)) =>
            let _ = g(C, C/c(f));
            match h | refl() => Eq/refl() end;

        def id(A: Type, a: A) -> A => a;
        def declared(f: (A: Type, a: A) -> A) -> Nat =>
            let g = id;
            let _ = g(C, C/c(f));
            let _ = (h: Eq()(C/c(f), C/c((A, a) => g(A, a)))) => match h | refl() => 1 end;
            0;

        def index(g: (A: Type, a: A) -> A, y: D((A, a) => g(A, a))) -> Nat =>
            let _ = g(C, C/c((A, a) => g(A, a)));
            match y | d(f) => f(Nat, 1) end;

        def one(
            f: (A: Type, a: A) -> A,
            k: (A: Type, a: A) -> A,
            h: Eq()(C/c(f), C/c(k)),
        ) -> Eq()(f(Nat, 1), k(Nat, 1)) =>
            match h | refl() => Eq/refl() end;

        /std/print("ok")
        "#,
        b"ok",
    );
}

// A proposition's constructor breaks the chain between a value and itself as well: `t(squash(x))` holds `x` beneath a proof, and two proofs of `Squash(T)` are one, so the two sides of `one` are one value, and at them the case `x ~ t(squash(x))` is met. Its arm is owed. It fails where the search for a proper part goes beneath a proposition's constructor, which excuses the arm and proves anything of `one`. The refusal leaves the arm out.
#[test]
fn a_value_met_against_a_constructor_holding_it_beneath_a_proof_is_reachable() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct Squash(A: Type): pub Prop
        | squash(A)
        end

        induct T: Type
        | w()
        | t(Squash(T))
        end

        def one: Eq()(T/t(Squash/squash(T/w())), T/t(Squash/squash(T/t(Squash/squash(T/w()))))) =
            Eq/refl();

        def owed(@x: T, e: Eq()(x, T/t(Squash/squash(x)))) -> Nat => match e | refl() => 0 end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("match e | refl() => 0 end", "match e end")])
    .by_elaborator_in("/owed", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// An equation the unifier leaves standing, `g(n)` against `g(m) + 1`, keeps a case's type apart from its scrutinee's: in its own arm `h` is `same` at `Same(g(n), g(n))`, the type the certifier binds it at, and it is typed there by the elaborator too, so handed back where the type it was declared at is expected it is refused where it stands. The control hands back a second hypothesis of that type, which the arm re-types by nothing. The family is the program's own, since a match on an `Eq` would be on a parameter of a function and leave `h` its type.
#[test]
fn a_scrutinee_is_typed_in_its_own_arm_as_its_case_is() {
    control(
        r#"
        use /std/{Nat}

        induct Same: (Nat, Nat) -> Prop
        | same(@z: Nat): (z, z)
        end

        def kept(g: (Nat) -> Nat, n: Nat, m: Nat, h: Same(g(n), g(m) + 1), k: Same(g(n), g(m) + 1)) -> Same(g(n), g(m) + 1) =>
            match h | same() => k end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("same() => k", "same() => h")])
    .by_elaborator_in("/kept", |error| {
        matches!(error, Error::TypeMismatch { inferred, .. } if pinned(inferred) == "/Same(g(n), g(n))")
    });
}

// The facts read a scrutinee in its own arm at the type it has there, and the equation it was declared at off the name bound for it above its match, which keeps that type. So a bound asked in the arm is proved from a hypothesis that states it and, with that stating nothing, from the scrutinee's own type, and no proof is handed to the certifier at another type. The refusal claims more than the equation says.
#[test]
fn a_bound_in_an_arm_follows_from_the_equation_its_scrutinee_was_declared_at() {
    control(
        r#"
        use /std/{Nat, Eq, Bool, prove}

        def below(g: (Nat) -> Nat, n: Nat, m: Nat, h: Eq()(g(n), g(m) + 1), k: Eq()(g(n), g(m) + 1)) -> Bool/Holds(g(m) <= g(n)) =>
            match h | refl() => prove() end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .edited(&[("k: Eq()(g(n), g(m) + 1)", "k: Eq()(n, n)")], b"ok")
    .refused(&[("Bool/Holds(g(m) <= g(n))", "Bool/Holds(g(m) + 2 <= g(n))")])
    .by_elaborator_in("/below", |error| {
        matches!(error, Error::UndischargedBound { .. })
    });
}

// Two literals of one structure are one value exactly where their fields are, as two tuples are: `P { x = u, y = v } ~ P { x = 1, y = 2 }` refines `u` to `1` and `v` to `2`. The refusal claims what only the other field could say.
#[test]
fn a_struct_literal_is_taken_apart_field_by_field() {
    control(
        r#"
        use /std/{Nat, Eq}

        struct P: Type { x: Nat, y: Nat }

        def first(u: Nat, v: Nat, h: Eq()(P { x = u, y = v }, P { x = 1, y = 2 })) -> Eq()(u, 1) =>
            match h | refl() => Eq/refl() end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("-> Eq()(u, 1) =>", "-> Eq()(u, 2) =>")])
    .by_elaborator_in("/first", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A field read an index equation names is solved as a variable is, its record opened over its fields at the arm's head: a struct pattern binds projections, so `a.x` is the only name a field has, and a `refl()` match on `Eq()(a.x, b.x)` makes the two one as one on `Eq()(n, m)` does `m` and `n`. So two records are one by a match for each field, at a struct as at a tuple, a hypothesis that equates a field is used by a match on it, and a field at `Type` takes the type it is equated with. Each refusal drops one match, and what rested on it is refused where it is written.
#[test]
fn a_field_read_an_index_equation_names_is_solved() {
    let control = control(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{True, Holds}

        struct P: Type { x: Nat, y: Nat }

        struct Any: Type { T: Type, v: T }

        def fields(a: P, b: P, hx: Eq()(a.x, b.x), hy: Eq()(a.y, b.y)) -> Eq()(a, b) =>
            let refl() = hx;
            let refl() = hy;
            Eq/refl();

        def pair(a: {Nat, Nat}, b: {Nat, Nat}, h0: Eq()(a.0, b.0), h1: Eq()(a.1, b.1)) -> Eq()(a, b) =>
            let refl() = h0;
            let refl() = h1;
            Eq/refl();

        def three(p: P, h: Eq()(p.x, 3)) -> Holds(p.x == 3) =>
            let refl() = h;
            True/qed();

        def any(a: Any, e: Eq()(a.T, Nat)) -> Nat =>
            let refl() = e;
            a.v + 1;

        /std/print("ok")
        "#,
        b"ok",
    );
    for (from, to, at) in [
        ("let refl() = hy;", "let _ = hy;", "/fields"),
        ("let refl() = h1;", "let _ = h1;", "/pair"),
        ("let refl() = h;", "let _ = h;", "/three"),
        ("let refl() = e;", "let _ = e;", "/any"),
    ] {
        control
            .refused(&[(from, to)])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// A list field met against a longer list holding it is refuted as `l` met against `[1, ..l]` is, its record opened over its fields, so the match needs no arm. The refusal holds another record's field there, which may be anything.
#[test]
fn a_field_read_met_against_a_longer_list_holding_it_is_impossible() {
    control(
        r#"
        use /std/{Nat, Eq, List}

        struct L: Type { l: List(Nat) }

        def never(p: L, q: L, h: Eq()(p.l, [1, ..p.l])) -> Nat => match h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("h: Eq()(p.l, [1, ..p.l])", "h: Eq()(p.l, [1, ..q.l])")])
    .by_elaborator_in("/never", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// A record is opened over its fields where the certifier solves its variable, and is left closed elsewhere. In the arm of the match on `rem(@A, [], m.root, k)` that call is known to be its case, which leads to `m`, and the literal of `m`'s fields names `A` as the call does: so `m` is no variable the literal solves, and the match on `back` says what it does by moving its goal. Where the call names no `A` the record opens, and the program is taken as well. The refusal claims a lower bound.
#[test]
fn a_record_what_an_arm_knows_leads_back_to_is_not_opened() {
    let held = control(
        r#"
        use /std/{Nat, List, Eq}
        use /std/Bool/{Holds}

        induct Gone(n: Nat): Type | gone(k: Nat) | absent(m: Nat, @back: Eq()(m, n)) end
        struct M(A: Type): Type { root: Nat, @sound: Holds(root <= 9), held: List(A) }

        def rem(@B: Type, xs: List(B), t: Nat, k: Nat) -> Gone(t) => Gone/absent(t, @Eq/refl());

        pub def f(@A: Type, m: M(A), k: Nat) -> Nat =>
            match rem(@A, [], m.root, k)
            | gone(_) => 0
            | absent(n2, @back) =>
                let s: Holds(n2 <= 9) = match Eq/sym(back) | refl() => m.sound end;
                1
            end;

        /std/print("ok")
        "#,
        b"ok",
    );

    held.edited(&[("rem(@A, [],", "rem(@Nat, [],")], b"ok")
        .refused(&[("let s: Holds(n2 <= 9) =", "let s: Holds(n2 <= 8) =")])
        .by_elaborator_in("/f", |error| matches!(error, Error::TypeMismatch { .. }));
    held.refused(&[("let s: Holds(n2 <= 9) =", "let s: Holds(n2 <= 8) =")])
        .by_elaborator_in("/f", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A record known after one of its fields is held to what the field is: `p.x` is `3`, and `p` is then the literal whose `x` is `5`, so `3` is `5` and the match needs no arm. The refusal's literal holds `3` there, and the case is reachable.
#[test]
fn a_root_solved_after_its_field_holds_the_literals_field_to_the_value() {
    control(
        r#"
        use /std/{Nat, Eq}

        struct P: Type { x: Nat, y: Nat }

        def never(p: P, h: Eq()((p.x, p), (3, P { x = 5, y = 0 }))) -> Nat => match h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("P { x = 5, y = 0 }", "P { x = 3, y = 0 }")])
    .by_elaborator_in("/never", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// A field read solved to another field read is read on through it, in either order the equations are matched and beneath a call, reduction meeting each read by its written spelling. The refusal drops the second match.
#[test]
fn a_field_read_solved_to_another_is_read_through_it() {
    control(
        r#"
        use /std/{Nat, Eq}

        struct P: Type { x: Nat, y: Nat }

        def id(p: P) -> P => p;

        def onward(p: P, q: P, r: P, e: Eq()(p.x, q.x), f: Eq()(q.x, r.x)) -> Eq()(id(p).x, r.x) =>
            let refl() = e;
            let refl() = f;
            Eq/refl();

        def backward(p: P, q: P, r: P, e: Eq()(p.x, q.x), f: Eq()(q.x, r.x)) -> Eq()(id(p).x, r.x) =>
            let refl() = f;
            let refl() = e;
            Eq/refl();

        def beneath(
            g: (Nat) -> Nat,
            p: P,
            q: P,
            r: P,
            e: Eq()(p.x, g(q.x)),
            f: Eq()(q.x, r.y),
        ) -> Eq()(id(p).x, g(id(r).y)) =>
            let refl() = e;
            let refl() = f;
            Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "let refl() = e;\n            let refl() = f;\n            Eq/refl();\n\n        def backward",
        "let refl() = e;\n            let _ = f;\n            Eq/refl();\n\n        def backward",
    )])
    .by_elaborator_in("/onward", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A case's binder is solved to an index that names an argument of the scrutinee: an arm on `f(n)` is in the case `box(@k)` with `k` the `h(n)` its type states, whatever `f` is applied to, as an arm on a hypothesis is. The scrutinee's own equation leads from `n` to `k`, and is recorded once the case is solved, which is when the certifier assumes it. `sized` answers its proof beside a number, so the match is code the program runs, and the proof is read past a call the program computed. The refusals claim another index and another argument's.
#[test]
fn a_case_is_solved_before_its_scrutinee_is_recorded() {
    let control = control(
        r#"
        use /std/{Nat, Eq}

        induct Box: (Nat) -> Type
        | box(@k: Nat): (k)
        end

        def size(@k: Nat, b: Box(k)) -> Nat => match b | box(@j) => j end;

        def equated(n: Nat, m: Nat, g: (Nat) -> Nat, f: (Nat) -> Eq()(g(n), m)) -> Eq()(g(n), m) =>
            match f(n) | refl() => Eq/refl() end;

        def sized(n: Nat, m: Nat, h: (Nat) -> Nat, f: (k: Nat) -> Box(h(k))) -> {Nat, Eq()(size(f(n)), h(n))} =>
            match f(n) | box() => (0, Eq/refl()) end;

        /std/print("ok")
        "#,
        b"ok",
    );
    for to in [
        "-> {Nat, Eq()(size(f(n)), h(n) + 1)} =>",
        "-> {Nat, Eq()(size(f(n)), h(m))} =>",
        "-> {Nat, Eq()(size(f(n)), n)} =>",
    ] {
        control
            .refused(&[("-> {Nat, Eq()(size(f(n)), h(n))} =>", to)])
            .by_elaborator_in("/sized", |error| {
                matches!(error, Error::TypeMismatch { .. })
            });
    }
}

// A field read is solved where the proof matched is a call, as where it is a variable: a concept's law at two records' fields, and one a parameter takes the records themselves of. The refusal matches the law at the other field.
#[test]
fn a_field_read_is_solved_where_its_proof_is_a_call() {
    control(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{Holds}
        use /std/ops/{Eql}

        struct D: Type { nanos: Nat, other: Nat }

        def by_law(a: D, b: D, h: Holds(a.nanos == b.nanos)) -> Eq()(a.nanos, b.nanos) =>
            match Eql/Lawful/eq(a.nanos, b.nanos, h) | refl() => Eq/refl() end;

        def by_parameter(a: D, b: D, f: (a: D, b: D) -> Eq()(a.nanos, b.nanos)) -> Eq()(a.nanos, b.nanos) =>
            match f(a, b) | refl() => Eq/refl() end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "h: Holds(a.nanos == b.nanos)) -> Eq()(a.nanos, b.nanos) =>",
        "h: Holds(a.nanos == b.nanos)) -> Eq()(a.other, b.other) =>",
    )])
    .by_elaborator_in("/by_law", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// An inferred type argument names no local the occurs check follows. The metavariable it was stands over every local in scope where it was born, `b` among them, and the first arm's equation holds it in its case value; read so, the equation leads from `a` to `b`, and the second arm does not solve `b.f1`. It is solved whether the argument is inferred or written, through a law a parameter takes and through a concept's. The refusal drops the second match.
#[test]
fn an_inferred_type_argument_names_no_local_an_arm_solves() {
    let control = control(
        r#"
        use /std/{Bool, Eq}
        use /std/Bool/{Holds}
        use /std/ops/{Eql}

        struct S: Type { f0: Bool, f1: Bool }

        def inferred(l: (@A: Type, x: A, y: A) -> Eq()(x, y), a: S, b: S) -> Eq()(a, b) =>
            let refl() = l(a.f0, b.f0);
            let refl() = l(a.f1, b.f1);
            Eq/refl();

        def written(l: (@A: Type, x: A, y: A) -> Eq()(x, y), a: S, b: S) -> Eq()(a, b) =>
            let refl() = l(@Bool, a.f0, b.f0);
            let refl() = l(@Bool, a.f1, b.f1);
            Eq/refl();

        def law(a: S, b: S, p: Holds(a.f0 == b.f0), q: Holds(a.f1 == b.f1)) -> Eq()(a, b) =>
            let refl() = Eql/Lawful/eq(a.f0, b.f0, p);
            let refl() = Eql/Lawful/eq(a.f1, b.f1, q);
            Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    );
    for (from, to, at) in [
        (
            "let refl() = l(a.f1, b.f1);",
            "let _ = l(a.f1, b.f1);",
            "/inferred",
        ),
        (
            "let refl() = Eql/Lawful/eq(a.f1, b.f1, q);",
            "let _ = Eql/Lawful/eq(a.f1, b.f1, q);",
            "/law",
        ),
    ] {
        control
            .refused(&[(from, to)])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// Two fields of one record are solved against each other as two variables are, since the record is opened over its fields first: nothing is asked of the other side but that it is not the variable. Refused are a field against a value over that field, which nothing solves, and a claim of another value.
#[test]
fn two_fields_of_one_record_are_solved_against_each_other() {
    let solved = control(
        r#"
        use /std/{Nat, Eq}

        induct Same: (Nat, Nat) -> Prop
        | same(@z: Nat): (z, z)
        end

        def step(n: Nat) -> Nat => match n | 0 => 1 | m + 1 => step(m) end;

        def one(p: {Nat, Nat}, h: Same(p.0, p.1)) -> Eq()(p.0, p.1) =>
            let same() = h;
            Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    );

    for edits in [
        &[
            ("h: Same(p.0, p.1)", "h: Same(p.0, step(p.0))"),
            ("Eq()(p.0, p.1) =>", "Eq()(p.0, step(p.0)) =>"),
        ][..],
        &[("Eq()(p.0, p.1) =>", "Eq()(p.0, 0) =>")],
    ] {
        solved
            .refused(edits)
            .by_elaborator_in("/one", |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// What a match says of a record's field is kept where a later one says what the record is, whichever comes first: the field is a variable once the record is opened over its fields, and the later equation is read with it solved. Each refusal claims another number.
#[test]
fn what_is_said_of_a_field_is_kept_once_the_record_is_known() {
    for (first, second) in [("h", "k"), ("k", "h")] {
        for (claim, other) in [
            ("m.q, 0", "m.q, 1"),
            ("d.in.q, 0", "d.in.q, 1"),
            ("d.in, S { q = 0, t = 1 }", "d.in, S { q = 1, t = 1 }"),
        ] {
            control(
                &fill!(
                    r#"
                    use /std/{Nat, Eq}

                    struct S: Type { q: Nat, t: Nat }
                    struct D: Type { in: S, n: Nat }

                    def f(m: S, d: D, h: Eq()(m.q, d.in.q), k: Eq()(d.in, S { q = 0, t = 1 })) -> Eq()(${claim}) =>
                        match ${first} | refl() => match ${second} | refl() => Eq/refl() end end;

                    /std/print("ok")
                    "#,
                    claim,
                    first,
                    second
                ),
                b"ok",
            )
            .refused(&[(&fill!("Eq()(${claim}) =>", claim), &fill!("Eq()(${other}) =>", other))])
            .by_elaborator_in("/f", |error| matches!(error, Error::TypeMismatch { .. }));
        }
    }
}

// An index that is a field of another is read as the field it is, in either order of the two: `q.0` is a pair whose first is `q.0.0`, so a case that puts `two()` in the pair and `one()` beside it is one no value is of, and its arm is left out. Each refusal is over a case a value can be of.
#[test]
fn an_index_that_is_a_field_of_another_is_told_apart_from_it() {
    for (indices, case, reachable, at) in [
        (
            "(Two, {Two, Nat})",
            "(Two/one(), (Two/two(), n))",
            "(Two/two(), (Two/two(), n))",
            "Clash(q.0.0, q.0)",
        ),
        (
            "({Two, Nat}, Two)",
            "((Two/two(), n), Two/one())",
            "((Two/two(), n), Two/two())",
            "Clash(q.0, q.0.0)",
        ),
    ] {
        control(
            &fill!(
                r#"
                use /std/{Nat}
                use /std/Bool/{False}

                induct Two: Type | one() | two() end
                induct Clash: ${indices} -> Type | mk(n: Nat): ${case} end

                def f(q: {{Two, Nat}, Nat}, e: ${at}) -> False => match e end;

                /std/print("ok")
                "#,
                indices,
                case,
                at
            ),
            b"ok",
        )
        .refused(&[(case, reachable)])
        .by_elaborator_in("/f", |error| matches!(error, Error::MatrixUncovered { .. }));
    }
}

// What an arm says of a field is read in that arm and nowhere else: under the `true` arm's match on `h`, `p` is a literal whose `x` is `3` and `k(p)` reduces to `1`, and the `false` arm, elaborated after it, reads `k(p)` as no spelling settled and no reduct remembered there left it. The refusal claims the `true` arm's fact in the `false` arm.
#[test]
fn a_field_equation_is_read_in_its_own_arm_alone() {
    control(
        r#"
        use /std/{Nat, Eq, Bool}

        struct P: Type { x: Nat, y: Nat }

        def k(p: P) -> Nat => match p.x | 3 => 1 | _ => 0 end;

        def local(p: P, b: Bool, h: Eq()(p.x, 3)) -> Nat =>
            match b
            | true =>
                let refl() = h;
                let _: Eq()(k(p), 1) = Eq/refl();
                0
            | false =>
                let _: Eq()(k(p), k(p)) = Eq/refl();
                0
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Eq()(k(p), k(p))", "Eq()(k(p), 1)")])
    .by_elaborator_in("/local", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A recursion whose descent only an equation on a field shows is not graded as descending: the size order reads what reduction took apart and nothing an inversion concluded, so `p.x`, which is `j` in the arm, is no value below `n`. The control's call names `j` itself.
#[test]
fn a_recursion_only_a_field_equation_shows_descending_does_not_descend() {
    control(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{True}

        struct P: Type { x: Nat, y: Nat }

        def g(n: Nat, p: P, e: (m: Nat) -> Eq()(p.x, m)) -> True =>
            match n
            | 0 => True/qed()
            | j + 1 =>
                let refl() = e(j);
                g(j, p, e)
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops("/g", &[("g(j, p, e)", "g(p.x, p, e)")]);
}

// A part whose type names another part is equated once that one is: `b` of `pack(n, b)` where the numbers are one, `a` at the type solved ahead of it, and a part typed by one that is itself typed by another. The refusals: the type the parts stand at is solved to the other's and to no third, and where it stands nothing is said of what it types, two lists of types that may differ being one type and their elements' no more so.
#[test]
fn a_part_typed_by_another_is_solved_once_that_one_is() {
    let control = control(
        r#"
        use /std/{Nat, Eq, List}

        induct Vec: (Nat) -> Type | nil(): (0) | cons(n: Nat, rest: Vec(n)): (n + 1) end
        induct Pack: Type | pack(n: Nat, v: Vec(n)) end
        induct Any: Type | any(A: Type, a: A) end
        induct Deep: Type | deep(n: Nat, v: Vec(n), e: Eq()(v, v), w: Vec(n)) end
        induct Held: Type | held(A: Type, l: List(A), a: A) end

        def packed(n: Nat, a: Vec(n), b: Vec(n), h: Eq()(Pack/pack(n, a), Pack/pack(n, b))) -> Eq()(a, b) =>
            match h | refl() => Eq/refl() end;
        def typed(A: Type, B: Type, a: A, b: B, h: Eq()(Any/any(A, a), Any/any(B, b))) -> Eq()(A, B) =>
            match h | refl() => Eq/refl() end;
        def last(n: Nat, v: Vec(n), w: Vec(n), x: Vec(n), h: Eq()(Deep/deep(n, v, Eq/refl(), w), Deep/deep(n, v, Eq/refl(), x))) -> Eq()(w, x) =>
            match h | refl() => Eq/refl() end;
        def element(A: Type, l: List(A), a: A, b: A, h: Eq()(Held/held(A, l, a), Held/held(A, [], b))) -> Eq()(a, b) =>
            match h | refl() => Eq/refl() end;

        /std/print("ok")
        "#,
        b"ok",
    );
    for (from, to, at) in [
        (
            "Eq()(Any/any(A, a), Any/any(B, b))) -> Eq()(A, B)",
            "Eq()(Any/any(A, a), Any/any(A, a))) -> Eq()(A, B)",
            "/typed",
        ),
        (
            "h: Eq()(Any/any(A, a), Any/any(B, b))) -> Eq()(A, B)",
            "h: Eq()(List(A), List(B))) -> Eq()(A, B)",
            "/typed",
        ),
        (
            "Deep/deep(n, v, Eq/refl(), x))) -> Eq()(w, x)",
            "Deep/deep(n, v, Eq/refl(), w))) -> Eq()(w, x)",
            "/last",
        ),
    ] {
        control
            .refused(&[(from, to)])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// An index may be typed by a field of another index: `x` and `y` stand at `p.0`, which `p`'s own equation solves to `Nat`, so both are `0` wherever `p` stands among them. The refusal puts another number at one of the two.
#[test]
fn an_index_typed_by_a_field_of_another_is_solved_beside_it() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct Last: ({A: Type, b: A, d: A, p: {Type, Nat}}) -> Type
        | mk(n: Nat): ((Nat, 0, 0, (Nat, n)))
        end
        induct Second: ({A: Type, p: {Type, Nat}, b: A, d: A}) -> Type
        | mk(n: Nat): ((Nat, (Nat, n), 0, 0))
        end

        def last(p: {Type, Nat}, x: p.0, y: p.0, e: Last((p.0, x, y, p))) -> Eq()(x, y) =>
            match e | mk(_) => Eq/refl() end;
        def second(p: {Type, Nat}, x: p.0, y: p.0, e: Second((p.0, p, x, y))) -> Eq()(x, y) =>
            match e | mk(_) => Eq/refl() end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("((Nat, 0, 0, (Nat, n)))", "((Nat, 0, 1, (Nat, n)))")])
    .by_elaborator_in("/last", |error| matches!(error, Error::TypeMismatch { .. }));
}

// Where the record is no index itself, its field is one, which the case's own type solves: `x` and `y`, at `p.0`, are both what the case holds there, of a value and of a proof. The refusals put another number at one of the two.
#[test]
fn an_index_typed_by_a_field_the_case_solves_is_solved_after_it() {
    let control = control(
        r#"
        use /std/{Nat, Eq}

        induct Apart: (A: Type, b: A, d: A) -> Type | mk(): (Nat, 0, 0) end
        induct Proof: (A: Type, b: A, d: A) -> Prop | mk(): (Nat, 3, 3) end

        def apart(p: {Type, Nat}, x: p.0, y: p.0, e: Apart(p.0, x, y)) -> Eq()(x, y) =>
            match e | mk() => Eq/refl() end;
        def proof(p: {Type, Nat}, x: p.0, y: p.0, e: Proof(p.0, x, y)) -> Eq()(x, y) =>
            match e | mk() => Eq/refl() end;

        /std/print("ok")
        "#,
        b"ok",
    );
    for (from, to, at) in [
        ("(Nat, 0, 0) end", "(Nat, 0, 1) end", "/apart"),
        ("(Nat, 3, 3) end", "(Nat, 3, 4) end", "/proof"),
    ] {
        control
            .refused(&[(from, to)])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// A value a definition gives names no local, so no arm holds it to its case, and it is matched at its indices all the same: the one case `two` may be is told by them, and the arm knows its payload. The refusal leaves out the case it is.
#[test]
fn a_value_a_definition_gives_is_matched_at_its_indices() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct Run: (Nat) -> Type | stop(): (0) | more(@m: Nat, rest: Run(m)): (m + 1) end

        def two: Run(2) = Run/more(Run/more(Run/stop()));
        def length(@n: Nat, r: Run(n)) -> Nat => match r | stop() => 0 | more(rest) => length(rest) + 1 end;
        def past(r: Run(1)) -> Nat => length(r);
        def one(n: Nat) -> Nat => match two | more(rest) => past(rest) + n end;

        match one(1) | 2 => /std/print("ok") | _ => /std/print("no") end
        "#,
        b"ok",
    )
    .refused(&[("match two | more(rest) => past(rest) + n end", "match two | stop() => n end")])
    .by_elaborator_in("/one", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// A variable is solved only where its equation is homogeneous, its type naming no equation that still stands, the precondition Agda's solution rule states. Over the indices `{A: Type, a: A}`, `bump`'s `({Nat, Nat}, (m, n)) ~ ({Bool, Bool}, (true, false))` leaves its first component standing, so its second is between values of two types, and `m` is no `true`: solved, the elaborator read `m` at `Nat` and took `m + n`, and the certifier, which types the solution, refused it. `zero`'s first component is one term on both sides, so `m := 0`. The refusal makes `zero`'s case another type, which leaves its `m` unsolved as `bump`'s is.
#[test]
fn a_solution_across_a_standing_type_equation_is_not_taken() {
    control(
        r#"
        use /std/{Nat, Bool, Eq}

        induct Same: ({A: Type, a: A}) -> Type
        | mk(u: Nat): (({Nat, Nat}, (0, u)))
        end

        induct Other: ({A: Type, a: A}) -> Type
        | mk(u: Nat): (({Bool, Bool}, (true, false)))
        end

        def zero(m: Nat, n: Nat, x: Same(({Nat, Nat}, (m, n)))) -> Eq()(m, 0) =>
            match x | mk(_) => Eq/refl() end;

        def bump(m: Nat, n: Nat, x: Other(({Nat, Nat}, (m, n)))) -> Nat =>
            match x | mk(_) => m + n end;

        let _ = zero(0, 3, Same/mk(3));

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        (
            "| mk(u: Nat): (({Nat, Nat}, (0, u)))",
            "| mk(u: Nat): (({Nat, Bool}, (0, true)))",
        ),
        ("        let _ = zero(0, 3, Same/mk(3));\n", ""),
    ])
    .by_elaborator_in("/zero", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A record literal against a side that is none is one equation for each slot, the literal's field against the side's projection, read off the equation at the arm's head: Agda's `EtaExpandEquation`. So `refl()` over `(m, n) ~ g(c)` teaches `n = g(c).1`, in either orientation and through a nested literal. The refusal claims the other slot.
#[test]
fn a_literal_against_a_call_is_solved_by_its_fields() {
    control(
        r#"
        use /std/{Nat, Eq}

        def first(g: (Nat) -> {Nat, Nat}, c: Nat, m: Nat, n: Nat, h: Eq()((m, n), g(c))) -> Eq()(n, g(c).1) =>
            let refl() = h;
            Eq/refl();

        def swapped(g: (Nat) -> {Nat, Nat}, c: Nat, m: Nat, n: Nat, h: Eq()(g(c), (m, n))) -> Eq()(m, g(c).0) =>
            let refl() = h;
            Eq/refl();

        def nested(g: (Nat) -> {{Nat, Nat}, Nat}, c: Nat, m: Nat, n: Nat, k: Nat, h: Eq()(((m, n), k), g(c))) -> Eq()(n, g(c).0.1) =>
            let refl() = h;
            Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("-> Eq()(n, g(c).1) =>", "-> Eq()(n, g(c).0) =>")])
    .by_elaborator_in("/first", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A structure literal is taken apart slot by slot in its normal form, every slot of the field telescope in order, so a hidden field written before a plain one is read at its own slot and the plain one at its: `l = g(c).len` and `m = g(c).v`. The refusal claims `m` at the hidden slot.
#[test]
fn a_hidden_field_is_taken_at_its_own_slot() {
    control(
        r#"
        use /std/{Nat, Eq}

        struct S: Type {
            @len: Nat,
            v: Nat,
        }

        def hidden(g: (Nat) -> S, c: Nat, l: Nat, m: Nat, h: Eq()(S { @len = l, v = m }, g(c))) -> Eq()(l, g(c).len) =>
            let refl() = h;
            Eq/refl();

        def plain(g: (Nat) -> S, c: Nat, l: Nat, m: Nat, h: Eq()(S { @len = l, v = m }, g(c))) -> Eq()(m, g(c).v) =>
            let refl() = h;
            Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("-> Eq()(l, g(c).len) =>", "-> Eq()(m, g(c).len) =>")])
    .by_elaborator_in("/hidden", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A record a literal reads is no solution of the literal, which the occurs check refuses, and the literal is taken apart instead: `p ~ (p.0, 5)` is `p.0 ~ p.0`, one term, and `p.1 ~ 5`, a field solved. The refusal claims `p.0`, which nothing solves.
#[test]
fn a_literal_against_a_variable_it_reaches_is_solved_by_its_fields() {
    control(
        r#"
        use /std/{Nat, Eq}

        def second(p: {Nat, Nat}, h: Eq()(p, (p.0, 5))) -> Eq()(p.1, 5) =>
            let refl() = h;
            Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("-> Eq()(p.1, 5) =>", "-> Eq()(p.0, 5) =>")])
    .by_elaborator_in("/second", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A slot whose projection reaches its own variable leaves it unsolved, as the occurs check leaves any: `(m, n) ~ g(m)` is `m ~ g(m).0`, which `m` cannot be solved to, and `n ~ g(m).1`, which solves `n`. The refusal claims `m`.
#[test]
fn a_variable_reaching_its_own_field_is_left_unsolved() {
    control(
        r#"
        use /std/{Nat, Eq}

        def own(g: (Nat) -> {Nat, Nat}, m: Nat, n: Nat, h: Eq()((m, n), g(m))) -> Eq()(n, g(m).1) =>
            let refl() = h;
            Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("-> Eq()(n, g(m).1) =>", "-> Eq()(m, g(m).0) =>")])
    .by_elaborator_in("/own", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A slot is a clash only where its two values are apart: under the arm that takes `g(c).0` to be `1`, `(0, n) ~ g(c)` is `0 ~ 1` at its first slot, which no value is, so the match on `h` needs no arm. The refusal takes `g(c).0` to be `0`, where the case is reachable.
#[test]
fn a_clash_through_a_field_is_one_only_where_its_values_are_apart() {
    control(
        r#"
        use /std/{Nat, Eq}

        def apart(g: (Nat) -> {Nat, Nat}, c: Nat, n: Nat, h: Eq()((0, n), g(c))) -> Nat =>
            match g(c).0
            | 1 => match h end
            | _ => 0
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("| 1 => match h end", "| 0 => match h end")])
    .by_elaborator_in("/apart", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// Two proofs of one proposition met at a slot are one, as they are anywhere inversion meets them: under the arm that takes `g(c).t` to be `b()`, `S { t = a() } ~ g(c)` is `a() ~ b()` at its slot, a clash where `Two` is data and no equation where it is a proposition. The refusal declares `Two` a proposition, where the case is reachable.
#[test]
fn two_proofs_of_one_proposition_at_a_slot_are_one() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct Two: Type
        | a()
        | b()
        end

        struct S: Type { t: Two }

        def apart(g: (Nat) -> S, c: Nat, h: Eq()(S { t = Two/a() }, g(c))) -> Eq()(1, 1) =>
            match g(c).t
            | b() => match h end
            | a() => Eq/refl()
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("induct Two: Type", "induct Two: Prop")])
    .by_elaborator_in("/apart", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// A literal is taken apart only against a side a lookup types at its record, and only where its equation is homogeneous: over `{A: Type, a: A}`, `({Nat, Nat}, (m, n)) ~ (W, f(0))` leaves `{Nat, Nat} ~ W` standing, and `f(0)` is a `W`, of which no projection is a component of `(m, n)`. Taken apart it would write `f(0).0` at a structure, read as a tuple's component.
#[test]
fn a_literal_against_a_side_of_another_record_is_not_taken_apart() {
    assert_eq!(
        run(r#"
        use /std/{Nat}

        struct W: Type { a: Nat, b: Nat }

        induct F: ({A: Type, a: A}) -> Type
        | mk(f: (Nat) -> W): ((W, f(0)))
        end

        def arm(m: Nat, n: Nat, x: F(({Nat, Nat}, (m, n)))) -> Nat =>
            match x
            | mk(_) => m + n
            end;

        /std/print("ok")
        "#),
        b"ok"
    );
}

// An equation whose type names one that stands is not solved where the standing part was met before it: `at` puts one `Box` in the first index and under `Wrap` in the second, so `{Nat, Nat} ~ {Bool, Bool}` stands in both, and `m`, at a type read off the second, is no `true`. The control writes the `Box` out at each place.
#[test]
fn a_solution_across_a_type_two_indices_name_is_not_taken() {
    let program = |stands: &str, matched: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}

            induct Code: Type | code(A: Type) end
            induct Box: Type | box(Code) end
            induct Wrap: Type | wrap(Box) end

            def El(w: Wrap) -> Type => match w | wrap(box(code(A))) => A end;
            def at(b: Box, x: El(Wrap/wrap(b))) -> {c: Box, w: Wrap, x: El(w)} => (b, Wrap/wrap(b), x);

            induct F: ({c: Box, w: Wrap, x: El(w)}) -> Type
            | mk(): (${stands})
            end

            def bump(m: Nat, n: Nat, x: F(${matched})) -> Nat => match x | mk() => m + n end;

            /std/print("ok")
            "#,
            stands,
            matched
        )
    };
    let apart = program(
        "(Box/box(Code/code({Bool, Bool})), Wrap/wrap(Box/box(Code/code({Bool, Bool}))), (true, false))",
        "(Box/box(Code/code({Nat, Nat})), Wrap/wrap(Box/box(Code/code({Nat, Nat}))), (m, n))",
    );
    let shared = program(
        "at(Box/box(Code/code({Bool, Bool})), (true, false))",
        "at(Box/box(Code/code({Nat, Nat})), (m, n))",
    );

    assert_eq!(run(&apart), b"ok");
    assert_eq!(run(&shared), b"ok");
}

/// Two field reads equated by a `refl()` match, and `matched`, one of them, matched for what it says of `other`.
const TWO_EQUAL_FIELDS: &str = r#"
use /std/{Nat, Eq}

def taught(p: {Nat, Nat}, q: {Nat, Nat}, e: Eq()(p.0, q.0)) -> Nat =>
    let refl() = e;
    match ${matched}
    | 0 => 0
    | k + 1 =>
        let _: Eq()(${other}, k + 1) = Eq/refl();
        1
    end;

/std/print("ok")
"#;

// An equation of two field reads is recorded one way round, and a match on either teaches both: the case is recorded at the term the read stands for. The refusals leave the equation unmatched.
#[test]
fn a_match_on_either_of_two_equal_fields_teaches_both() {
    for (matched, other) in [("p.0", "q.0"), ("q.0", "p.0")] {
        control(&fill!(TWO_EQUAL_FIELDS, matched, other), b"ok")
            .refused(&[("let refl() = e;", "let _ = e;")])
            .by_elaborator_in("/taught", |error| {
                matches!(error, Error::TypeMismatch { .. })
            });
    }
}

// What an arm learned of a field stays known past the equations met after it: in `gone`, where the field it matched is then equated with one that has no case; in `regress`, through a term the case was recorded at; in `later`, through two. The refusals claim another case.
#[test]
fn a_case_an_arm_learned_is_kept_past_a_later_equation() {
    let control = control(
        r#"
        use /std/{Nat, Eq}

        def gone(a: {Nat, Nat}, b: {Nat, Nat}, c: {Nat, Nat}, e: Eq()(c.0, b.0), g: Eq()(a, b)) -> Nat =>
            match a.0
            | 0 => 0
            | k + 1 =>
                let refl() = e;
                let refl() = g;
                let _: Eq()(a.0, k + 1) = Eq/refl();
                1
            end;

        def regress(
            a: {Nat, Nat},
            b: {Nat, Nat},
            c: {Nat, Nat},
            d: {Nat, Nat},
            e: Eq()(d.0, c.0),
            f: Eq()(b.0, a.0),
            g: Eq()(a, d),
        ) -> Nat =>
            let refl() = e;
            match c.0
            | 0 => 0
            | k + 1 =>
                let refl() = f;
                let refl() = g;
                let _: Eq()(c.0, k + 1) = Eq/refl();
                1
            end;

        def later(
            p: {Nat, Nat},
            q: {Nat, Nat},
            r: {Nat, Nat},
            s: {Nat, Nat},
            a: Eq()(p.0, q.0),
            b: Eq()(r.0, s.0),
            c: Eq()(s, q),
        ) -> Nat =>
            let refl() = a;
            let refl() = b;
            match q.0
            | 0 => 0
            | k + 1 =>
                let refl() = c;
                let _: Eq()(r.0, k + 1) = Eq/refl();
                1
            end;

        /std/print("ok")
        "#,
        b"ok",
    );
    for (claim, at) in [
        ("(a.0, k + 1)", "/gone"),
        ("(c.0, k + 1)", "/regress"),
        ("(r.0, k + 1)", "/later"),
    ] {
        control
            .refused(&[(claim, &claim.replace("+ 1", "+ 2"))])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

/// `read`, whose parameters are `binders`, which matches each proof of `matched` in turn and claims `claim`.
fn read_through(binders: &str, matched: &[&str], claim: &str) -> String {
    let matches = matched
        .iter()
        .map(|proof| format!("let refl() = {proof};"))
        .collect::<String>();

    fill!(
        r#"
        use /std/{Nat, Eq}

        def down(m: Nat) -> Nat => match m | 0 => 0 | x + 1 => x end;

        def read(${binders}) -> Eq()(${claim}) => ${matches} Eq/refl();

        /std/print("ok")
        "#,
        binders,
        matches,
        claim
    )
}

// A solution that makes two records one can turn an equation onto itself, or two or three onto each other, and a read followed through them comes to an end all the same. It can also land two on one key, as in the last two, and both are kept. The refusals claim another number.
#[test]
fn equations_a_solution_turns_onto_each_other_are_read_to_one_end() {
    for (binders, matched, claim) in [
        (
            "p: {Nat, Nat}, q: {Nat, Nat}, e: Eq()(p.0, q.0), f: Eq()(p, q)",
            &["e", "f"][..],
            "down(p.0), down(q.0)",
        ),
        (
            "p: {Nat, Nat}, q: {Nat, Nat}, r: {Nat, Nat}, s: {Nat, Nat}, a: Eq()(p.0, q.0), b: Eq()(r.0, s.0), c: Eq()(q, r), d: Eq()(p, s)",
            &["a", "b", "c", "d"][..],
            "down(p.0), down(q.0)",
        ),
        (
            "a: {Nat, Nat}, b: {Nat, Nat}, c: {Nat, Nat}, q: {Nat, Nat}, u: {Nat, Nat}, v: {Nat, Nat}, e1: Eq()(q.0, a.0), e2: Eq()(c.0, b.0), e3: Eq()(v.0, u.0), s1: Eq()(a, b), s2: Eq()(v, a), s3: Eq()(u, q)",
            &["e1", "e2", "e3", "s1", "s2", "s3"][..],
            "down(a.1 + 0), down(b.1)",
        ),
        (
            "a: {Nat, Nat}, b: {Nat, Nat}, c: {Nat, Nat}, q: {Nat, Nat}, u: {Nat, Nat}, v: {Nat, Nat}, e1: Eq()(q.0, a.0), e2: Eq()(v.0, u.0), e3: Eq()(c.0, b.0), s1: Eq()(a, b), s2: Eq()(v, a), s3: Eq()(u, q)",
            &["e1", "e2", "e3", "s1", "s2", "s3"][..],
            "q.0, c.0",
        ),
        (
            "a: {Nat, Nat}, b: {Nat, Nat}, c: {Nat, Nat}, q: {Nat, Nat}, u: {Nat, Nat}, v: {Nat, Nat}, e1: Eq()(q.0, a.0), e3: Eq()(c.0, b.0), s1: Eq()(a, b), s2: Eq()(v, a), s3: Eq()(u, q)",
            &["e1", "e3", "s1", "s2", "s3"][..],
            "q.0, c.0",
        ),
    ] {
        control(&read_through(binders, matched, claim), b"ok")
            .refused(&[(claim, &format!("{claim} + 1"))])
            .by_elaborator_in("/read", |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

/// `read`, whose parameters are `binders`, which takes each arm of `arms` inside the one before it, each written with `${body}` for what stands in it, and claims `claim` in the last.
fn read_in_arms(binders: &str, arms: &[&str], claim: &str) -> String {
    let body = arms.iter().rev().fold(
        fill!("let _: Eq()(${claim}) = Eq/refl(); 1", claim),
        |body, arm| format!("match {} end", fill!(*arm, body)),
    );

    fill!(
        r#"
        use /std/{Nat, Eq}

        def down(m: Nat) -> Nat => match m | 0 => 0 | x + 1 => x end;
        def same(n: Nat) -> Nat => n;
        def pick(u: Nat, x: Nat, y: Nat) -> Nat => match u | 0 => x | _ + 1 => y end;

        def read(${binders}, e: (x: Nat, y: Nat) -> Eq()(x, y)) -> Nat =>
            ${body};

        /std/print("ok")
        "#,
        binders,
        body
    )
}

// A field equated with a value always read through it is read to one end: a sum over itself, whose other summand is made zero, is a call made zero, or stands, a half of itself, a match on itself, and a sum over itself where it stood for another field already, which an arm then answers. The last two keep what they say of the field: a match that holds it in an arm not taken, and two fields each a sum over the other, one of them matched, whose claim is proved from the facts, the equation that closes the circle solving nothing. The refusals claim another number.
#[test]
fn a_field_equated_with_a_value_over_itself_is_read_to_one_end() {
    for (binders, arms, claim) in [
        (
            "p: {Nat, Nat}, q: {Nat, Nat}, k: Nat, a: Eq()(p.0, q.0 + k), c: Eq()(p, q)",
            &[
                "a | refl() => ${body}",
                "c | refl() => ${body}",
                "k | 0 => ${body} | _ + 1 => 0",
            ][..],
            "down(p.0), down(q.0 + 0)",
        ),
        (
            "p: {Nat, Nat}, q: {Nat, Nat}, k: Nat, w: Nat, a: Eq()(p.0, q.0 + pick(k, 0, w)), c: Eq()(p, q)",
            &[
                "a | refl() => ${body}",
                "c | refl() => ${body}",
                "k | 0 => ${body} | _ + 1 => 0",
            ][..],
            "down(p.0), down(q.0 + 0)",
        ),
        (
            "p: {Nat, Nat}, q: {Nat, Nat}, k: Nat, a: Eq()(p.0, q.0 + k), c: Eq()(p, q)",
            &["a | refl() => ${body}", "c | refl() => ${body}"][..],
            "down(p.0), down(same(p.0))",
        ),
        (
            "p: {Nat, Nat}, q: {Nat, Nat}, a: Eq()(p.0, q.0 / 2), c: Eq()(p, q)",
            &["a | refl() => ${body}", "c | refl() => ${body}"][..],
            "down(p.0), down(same(p.0))",
        ),
        (
            "p: {Nat, Nat}, q: {Nat, Nat}, a: Eq()(p.0, match q.0 | 0 => 5 | _ + 1 => 6 end), c: Eq()(p, q)",
            &["a | refl() => ${body}", "c | refl() => ${body}"][..],
            "down(p.0), down(same(p.0))",
        ),
        (
            "p: {Nat, Nat}, q: {Nat, Nat}, r: {Nat, Nat}, k: Nat, a: Eq()(q.0, p.0), b: Eq()(q.0, r.0 + k), c: Eq()(q, r)",
            &[
                "a | refl() => ${body}",
                "b | refl() => ${body}",
                "c | refl() => ${body}",
                "p.0 | 0 => ${body} | _ + 1 => 0",
            ][..],
            "q.0, 0",
        ),
        (
            "p: {Nat, Nat}, q: {Nat, Nat}, k: Nat, a: Eq()(p.0, match k | 0 => 5 | _ + 1 => q.0 end), c: Eq()(p, q)",
            &[
                "a | refl() => ${body}",
                "c | refl() => ${body}",
                "k | 0 => ${body} | _ + 1 => 0",
            ][..],
            "p.0, 5",
        ),
    ] {
        control(&read_in_arms(binders, arms, claim), b"ok")
            .refused(&[(claim, &format!("{claim} + 1"))])
            .by_elaborator_in("/read", |error| matches!(error, Error::TypeMismatch { .. }));
    }

    let round = read_in_arms(
        "p: {Nat, Nat}, q: {Nat, Nat}, r: {Nat, Nat}, s: {Nat, Nat}, k: Nat, j: Nat, a: Eq()(p.0, q.0 + k), b: Eq()(r.0, s.0 + j), c: Eq()(q, r), d: Eq()(p, s)",
        &[
            "a | refl() => ${body}",
            "b | refl() => ${body}",
            "c | refl() => ${body}",
            "d | refl() => ${body}",
            "p.0 | 0 => ${body} | _ + 1 => 0",
        ],
        "r.0, j",
    );
    control(&round.replace("Eq/refl(); 1", "/std/prove(); 1"), b"ok")
        .refused(&[("r.0, j)", "r.0, j + 1)")])
        .by_elaborator_in("/read", |error| {
            matches!(error, Error::UndischargedBound { .. })
        });
}

// Beside fields equated with values over themselves a guard hands them no term. `p.0` for `q.0 + k`, `r.0` for `s.0 + j`, `q` for `r` and `p` for `s` say `p.0` of itself, and the arm on `p.0` at `0` breaks the circle; beside them stand a guard `p2.1 < 9` and `p2.1` at `m + 1`, inside those arms or around them. A claim whose two sides hold one match on `m < 8` over `p.1` is one term as it stands: the guard is asked for nothing there, so `p.1` is not read, and a claim whose sides differ is refused as a mismatch and by no budget spent. The guard answers `m < 8` there as it does without those fields, and `m < 7` nowhere.
#[test]
fn a_guard_beside_a_field_equated_with_a_value_over_itself_hands_it_no_term() {
    let circle = "p: {Nat, Nat}, q: {Nat, Nat}, r: {Nat, Nat}, s: {Nat, Nat}, k: Nat, j: Nat, p2: {Nat, Nat}, a: Eq()(p.0, q.0 + k), b: Eq()(r.0, s.0 + j), c: Eq()(q, r), d: Eq()(p, s)";
    let chasing = [
        "a | refl() => ${body}",
        "b | refl() => ${body}",
        "c | refl() => ${body}",
        "d | refl() => ${body}",
        "p.0 | 0 => ${body} | _ + 1 => 0",
    ];
    let guard = [
        "p2.1 < 9 | true => ${body} | false => 0",
        "p2.1 | 0 => 0 | m + 1 => ${body}",
    ];
    let picked = "(match m < 8 | true => p.1 | false => 0 end)";
    let same = format!("{picked} + 0, {picked}");

    for arms in [
        [&chasing[..], &guard[..]].concat(),
        [&guard[..], &chasing[..]].concat(),
    ] {
        let accepted = control(&read_in_arms(circle, &arms, &same), b"ok");

        accepted
            .refused(&[(&same, &format!("{picked} + 1, {picked}"))])
            .by_elaborator_in("/read", |error| matches!(error, Error::TypeMismatch { .. }));
        control(&read_in_arms(circle, &arms, "m < 8, true"), b"ok")
            .refused(&[("m < 8, true", "m < 7, true")])
            .by_elaborator_in("/read", |error| matches!(error, Error::TypeMismatch { .. }));
    }
    control(
        &read_in_arms("p: {Nat, Nat}, p2: {Nat, Nat}", &guard, "m < 8, true"),
        b"ok",
    )
    .refused(&[("m < 8, true", "m < 7, true")])
    .by_elaborator_in("/read", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A sum answered with a sum that is itself once reduced is read to one end: at a floor of one, at a floor of two, through two equations, and through a call; and so is a field answered with a match that holds it in the arm taken. The last two come back to nothing they were at: one is read through two equations, and one meets its first sum again with its answer by a reduced spelling spent. The refusals claim another number.
#[test]
fn a_sum_answered_with_itself_is_read_to_one_end() {
    for (binders, arms, claim) in [
        (
            "n: Nat, k: Nat, a: Eq()(n, k + 1)",
            &[
                "a | refl() => ${body}",
                "n | 0 => 0 | j + 1 => ${body}",
                "e(k, j) | refl() => ${body}",
            ][..],
            "down(n), down(same(n))",
        ),
        (
            "n: Nat, k: Nat, w: Nat, a: Eq()(n, k + 2)",
            &[
                "a | refl() => ${body}",
                "n | 0 => 0 | j + 1 => ${body}",
                "e(j, w + 1) | refl() => ${body}",
                "e(k, w) | refl() => ${body}",
            ][..],
            "down(n), down(same(n))",
        ),
        (
            "n: Nat, m: Nat, k: Nat, l: Nat, a: Eq()(n, k + 1), b: Eq()(m, l + 1)",
            &[
                "a | refl() => ${body}",
                "b | refl() => ${body}",
                "n | 0 => 0 | j + 1 => ${body}",
                "m | 0 => 0 | i + 1 => ${body}",
                "e(j, l) | refl() => ${body}",
                "e(k, i) | refl() => ${body}",
            ][..],
            "down(n), down(same(n))",
        ),
        (
            "n: Nat, k: Nat, v: Nat, u: Nat, w: Nat, a: Eq()(n, k + 1)",
            &[
                "a | refl() => ${body}",
                "n | 0 => 0 | j + 1 => ${body}",
                "e(j, pick(u, v, w)) | refl() => ${body}",
                "e(k, v) | refl() => ${body}",
                "u | 0 => ${body} | _ + 1 => 0",
            ][..],
            "down(n), down(same(n))",
        ),
        (
            "p: {Nat, Nat}, q: {Nat, Nat}, k: Nat, a: Eq()(p.0, match k | 0 => 5 | _ + 1 => q.0 end), c: Eq()(p, q)",
            &[
                "a | refl() => ${body}",
                "c | refl() => ${body}",
                "k | 0 => 0 | _ + 1 => ${body}",
            ][..],
            "down(p.0), down(same(p.0))",
        ),
        (
            "n: Nat, k: Nat, l: Nat, a: Eq()(n, k + 1)",
            &[
                "a | refl() => ${body}",
                "n | 0 => 0 | j + 1 => ${body}",
                "l + 1 | 0 => 0 | i + 1 => ${body}",
                "e(j, l) | refl() => ${body}",
            ][..],
            "down(n), i",
        ),
        (
            "n: Nat, k: Nat, l: Nat, a: Eq()(n, k + 1)",
            &[
                "a | refl() => ${body}",
                "n | 0 => 0 | j + 1 => ${body}",
                "1 + l | 0 => 0 | i + 1 => ${body}",
                "e(j, l) | refl() => ${body}",
                "e(k, i) | refl() => ${body}",
            ][..],
            "down(n), down(l + 1)",
        ),
    ] {
        control(&read_in_arms(binders, arms, claim), b"ok")
            .refused(&[(claim, &format!("{claim} + 1"))])
            .by_elaborator_in("/read", |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// The same of real values: `n` is `k + 1` by one equation and `j + 1` by its match, and the proof that makes `j` the `k` it is turns the sum into itself. The refusal claims another number.
#[test]
fn a_number_known_by_two_equations_that_are_one_is_read_to_one_end() {
    control(
        r#"
        use /std/{Nat, Eq}

        def down(m: Nat) -> Nat => match m | 0 => 0 | x + 1 => x end;
        def link(n: Nat, k: Nat, j: Nat, a: Eq()(n, k + 1), b: Eq()(n, j + 1)) -> Eq()(k, j) =>
            match a | refl() => match b | refl() => Eq/refl() end end;

        def before(n: Nat, k: Nat, a: Eq()(n, k + 1)) -> Nat =>
            let refl() = a;
            match n
            | 0 => 0
            | j + 1 =>
                let refl() = link(n, k, j, a, Eq/refl());
                let _: Eq()(down(n), k) = Eq/refl();
                1
            end;

        /std/print(Nat/to_str(before(3, 2, Eq/refl())))
        "#,
        b"1",
    )
    .refused(&[("down(n), k)", "down(n), k + 1)")])
    .by_elaborator_in("/before", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// Fields that are types, equated with a type and with each other's: each of `former`'s is the list type one of them was equated with, and `level`'s are one through two equations.
#[test]
fn fields_that_are_types_are_equated_with_each_other() {
    assert_eq!(
        run(r#"
        use /std/{Nat, List, Eq, Option}

        def former(
            A: Type,
            p: {Type, Nat},
            q: {Type, Nat},
            r: {Type, Nat},
            e: Eq(@Type)(List(A), p.0),
            f: Eq(@Type)(r.0, q.0),
            g: Eq()(p, q),
            xs: List(A),
        ) -> Nat =>
            let refl() = e;
            let refl() = f;
            let refl() = g;
            let _: Eq(@Type)(p.0, List(A)) = Eq/refl();
            let _: Eq(@Type)(r.0, List(A)) = Eq/refl();
            match xs | [] => 0 | [_, .._] => 1 end;

        def level(
            p: {Type, Nat},
            q: {Type, Nat},
            s: {Type, Nat},
            r: {Type, Nat},
            e: Eq(@Type)(p.0, q.0),
            f: Eq(@Type)(r.0, s.0),
            g: Eq()(q, s),
            x: p.0,
        ) -> Option(p.0) =>
            let refl() = e;
            let refl() = f;
            let refl() = g;
            let _: Eq(@Type)(p.0, r.0) = Eq/refl();
            Option/some(x);

        /std/print("ok")
        "#),
        b"ok"
    );
}

// A type stands as what it is written as, and is put to no equation in force, so a field learned to be one type is not read as the other it later comes to: `p.0` is learned to be `At(y)` and then `p` to be `(At(x), 0)`, and `v: At(x)` is no `At(y)` for it. The proof that equates the two carries one to the other, which is the control.
#[test]
fn a_type_a_field_came_to_is_not_the_one_the_field_was_learned_to_be() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct At: (Nat) -> Type | at(n: Nat): (n) end

        pub def read(p: {Type, Nat}, x: Nat, y: Nat, e: Eq(@Type)(p.0, At(y)), g: Eq()(p, (At(x), 0)), v: At(x)) -> At(y) =>
            match g | refl() => Eq/subst((T: Type) => T, e, v) end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "match g | refl() => Eq/subst((T: Type) => T, e, v) end",
        "match e | refl() => match g | refl() => v end end",
    )])
    .by_elaborator_in("/read", |error| matches!(error, Error::TypeMismatch { .. }));
}

// What an arm records at the term its scrutinee stands for goes with the arm, though the equation it was read through stands outside: `life` claims the case again after the match; `held` a guard's answer the case decided there; `leak` a type equated in an arm. Each control makes the claim inside alone.
#[test]
fn a_case_recorded_at_another_term_answers_nothing_past_its_arm() {
    for (source, tail, claim, at) in [
        (
            r#"
            use /std/{Nat, Eq}
            def life(p: {Nat, Nat}, q: {Nat, Nat}, e: Eq()(p.0, q.0)) -> Nat =>
                let refl() = e;
                let inside: Nat = match q.0 | 0 => let _: Eq()(p.0, 0) = Eq/refl(); 1 | _ + 1 => 2 end;
                inside;
            /std/print("ok")
            "#,
            "                inside;",
            "let _: Eq()(p.0, 0) = Eq/refl(); inside;",
            "/life",
        ),
        (
            r#"
            use /std/{Bool, Nat, Eq}
            use /std/Bool/{True, Holds}
            def test(k: (Nat) -> Bool, n: Nat) -> Bool => match n | 0 => k(0) | _ + 1 => k(1) end;
            def held(k: (Nat) -> Bool, p: {Nat, Nat}, q: {Nat, Nat}, e: Eq()(p.0, q.0)) -> Nat =>
                let refl() = e;
                match test(k, p.0)
                | false => 0
                | true =>
                    let inside: Nat = match q.0 | 0 => let _: Holds(k(0)) = True/qed(); 1 | _ + 1 => 3 end;
                    inside
                end;
            /std/print("ok")
            "#,
            "                    inside\n",
            "let _: Holds(k(0)) = True/qed(); inside\n",
            "/held",
        ),
        (
            r#"
            use /std/{Nat, Eq, Option}
            struct Facts(p: {Type, Nat}, q: {Type, Nat}, r: {Type, Nat}): Type { n: Nat, a: Eq()(Nat, p.0), b: Eq()(r.0, q.0), c: Eq()(p, q) }
            def leak(p: {Type, Nat}, q: {Type, Nat}, r: {Type, Nat}, o: Option(Facts(p, q, r))) -> Nat =>
                let inside: Nat = match o | none() => 0 | some(t) => match t.a | refl() => match t.b | refl() => match t.c | refl() => let _: Eq(@Type)(Nat, r.0) = Eq/refl(); 1 end end end end;
                inside;
            /std/print("ok")
            "#,
            "                inside;",
            "let _: Eq(@Type)(Nat, r.0) = Eq/refl(); inside;",
            "/leak",
        ),
    ] {
        control(source, b"ok")
            .refused(&[(tail, claim)])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// An equation is recorded at the end of its case, not at the case: `r.0` recorded as `g(r.0)`, which stands for `0` already, would be read into itself once `g` unfolds.
#[test]
fn a_case_that_stands_for_another_is_recorded_as_that_one() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Eq}

        def g(n: Nat) -> Nat => match n | 0 => 1 | _ + 1 => 0 end;

        def masked(
            p: {Nat, Nat},
            q: {Nat, Nat},
            r: {Nat, Nat},
            e: Eq()(g(q.0), p.0),
            f: Eq()((r, r), (p, q)),
        ) -> Nat =>
            match g(r.0)
            | 0 =>
                let refl() = e;
                let refl() = f;
                let _: Eq()(g(r.1) + 0, g(r.1)) = Eq/refl();
                1
            | _ + 1 => 0
            end;

        /std/print("ok")
        "#),
        b"ok"
    );
}

// A field matched keeps its case past a match on the field it equals, in both arms of that match. Each refusal claims another case, the first in an arm the case known already rules out.
#[test]
fn a_case_is_kept_past_a_match_on_an_equal_field() {
    let control = control(
        r#"
        use /std/{Nat, Eq}

        def resum(p: {Nat, Nat}, q: {Nat, Nat}, e: Eq()(p.0, q.0)) -> Nat =>
            let refl() = e;
            match q.0
            | 0 => 0
            | k + 1 =>
                match p.0
                | 0 => let _: Eq()(q.0, k + 1) = Eq/refl(); 1
                | m + 1 => let _: Eq()(q.0, k + 1) = Eq/refl(); 2
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    );
    control
        .refused(&[("k + 1) = Eq/refl(); 1", "k + 2) = Eq/refl(); 1")])
        .by_elaborator_in("/resum", |error| {
            matches!(error, Error::TypeMismatch { .. })
        });
    control
        .refused(&[("k + 1) = Eq/refl(); 2", "k + 2) = Eq/refl(); 2")])
        .by_elaborator_in("/resum", |error| {
            matches!(error, Error::TypeMismatch { .. })
        });
}

// `f` makes `e` an equation of `p.0` and `g(p.0)`, recorded at `g(p.0)`, whose value is then the scrutinee: recorded at that too, `p.0` would answer itself for as long as the budget lasts. The refusal claims another number.
#[test]
fn a_field_equated_with_a_call_on_itself_does_not_answer_itself() {
    control(
        r#"
        use /std/{Nat, Eq}

        def turned(
            g: (Nat) -> Nat,
            p: {Nat, Nat},
            q: {Nat, Nat},
            e: Eq()(g(q.0), p.0),
            f: Eq()(q, p),
        ) -> Nat =>
            let refl() = e;
            let refl() = f;
            let _: Eq()(p.0 + 0, p.0) = Eq/refl();
            1;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("p.0 + 0", "p.0 + 1")])
    .by_elaborator_in("/turned", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// An equation of two fields stands inside the type of the next, which names the first: `b.data` is a vector of `a.len` by the equation matched before it alone.
#[test]
fn an_equated_field_is_read_in_the_type_of_a_later_one() {
    control(
        r#"
        use /std/{Nat, Eq, List}

        struct Sized: Type { len: Nat, data: List/Sized(Nat, len) }

        def one_by_one(
            l: (@n: Nat, x: List/Sized(Nat, n), y: List/Sized(Nat, n)) -> Eq()(x, y),
            a: Sized,
            b: Sized,
            e: Eq()(a.len, b.len),
        ) -> Eq()(a, b) =>
            let refl() = e;
            let refl() = l(@a.len, a.data, b.data);
            Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("let refl() = e;", "let _ = e;")])
    .by_elaborator_in("/one_by_one", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// An equation settled again is read with itself out of view, where one it hid answers once more: `p.0`, matched after `q.0`, hides that both are one, and `f`, restated once `g` and `h` have made its fields theirs, is recorded at the case they stand for and not at each other.
#[test]
fn equations_lead_to_no_circle_where_one_of_them_is_withheld() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Eq}

        def veiled(
            p: {Nat, Nat},
            q: {Nat, Nat},
            t: {Nat, Nat},
            u: {Nat, Nat},
            e: Eq()(p.0, q.0),
            f: Eq()(u.0, t.0),
            g: Eq()(p, t),
            h: Eq()(q, u),
        ) -> Nat =>
            let refl() = e;
            match q.0
            | 0 => 0
            | k + 1 =>
                match p.0
                | 0 => 0
                | m + 1 =>
                    let refl() = f;
                    let refl() = g;
                    let refl() = h;
                    let _: Eq()(p.1 + 0, p.1) = Eq/refl();
                    let _: Eq()(q.1 + 0, q.1) = Eq/refl();
                    1
                end
            end;

        /std/print("ok")
        "#),
        b"ok"
    );
}

// A variable the indices solve keeps the type it was declared at: `p`, solved to `(Nat, n)`, whose literal alone is a pair of the lowest sort, is handed to a function that takes a pair at any level, and is read there as its solution. A variable declared at a field read the case equates is checked at what the field is equated to. The refusal solves `p` to a pair that holds `Bool`.
#[test]
fn a_solved_variable_is_handed_on_at_its_declared_type() {
    control(
        r#"
        use /std/{Nat, Bool, Eq}

        def fst(p: {Type, Nat}) -> Type => p.0;
        induct At: ({Type, Nat}) -> Type | mk(n: Nat): ((Nat, n)) end

        def held(p: {Type, Nat}, e: At(p)) -> Type =>
            match e | mk(n) => fst(p) end;

        def same(p: {Type, Nat}, e: At(p)) -> Eq()(fst(p), Nat) =>
            match e | mk(n) => Eq/refl() end;

        induct Of: ({A: Type, b: A}) -> Type | of(): ((Nat, 0)) end

        def field(p: {Type, Nat}, x: p.0, e: Of((p.0, x))) -> Nat =>
            match e | of() => 1 end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("mk(n: Nat): ((Nat, n))", "mk(n: Nat): ((Bool, n))")])
    .by_elaborator_in("/same", |error| matches!(error, Error::TypeMismatch { .. }));
}

// What an index says of a field that is a type, a function into types or a proposition is written at the level the types stand at, and solved there: a value at `p.0` is taken at `Nat`, or at what another field is. The refusal takes a number at a type nothing equates with its own.
#[test]
fn an_equation_between_types_is_written_at_their_level() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        struct Family: Type { fam: (Nat) -> Type, at: Nat }
        struct Claim: Type { claim: Prop, n: Nat }

        induct Is: (Type) -> Type | is(): (Nat) end
        induct Always: ((Nat) -> Type) -> Type | always(): ((_) => Nat) end
        induct Says: (Prop) -> Type | says(): (True) end
        induct Alike: (Type, Type) -> Type | alike(X: Type): (X, X) end

        def of_type(p: {Type, Nat}, x: p.0, e: Is(p.0)) -> Nat => match e | is() => x end;
        def of_family(p: Family, x: p.fam(p.at), e: Always(p.fam)) -> Nat =>
            match e | always() => x end;
        def of_claim(p: Claim, h: p.claim, e: Says(p.claim)) -> True => match e | says() => h end;
        def of_two(p: {Type, Type}, x: p.0, e: Alike(p.0, p.1)) -> p.1 =>
            match e | alike(_) => x end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "def of_two(p: {Type, Type}, x: p.0,",
        "def of_two(p: {Type, Type}, x: Nat,",
    )])
    .by_elaborator_in("/of_two", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A variable solved to a type is held to the level the type is written at: `up(true)` is `Nat`, a small type, and `up` answers in `Type`, which is what the certifier checks the solution at. So the declaration has to state that level, at a tuple's component and at a function's answer alike. The refusal asks the solved variable's value for another type.
#[test]
fn a_solved_variable_is_held_to_the_level_its_value_is_written_at() {
    control(
        r#"
        use /std/{Nat, Bool}

        def up(b: Bool) -> Type => match b | true => Nat | false => Type end;
        def id(@T: Type, t: T) -> T => t;
        induct Wide: (Type) -> Type | wide(): ({Nat, up(true)}) end
        induct Answers: ((Nat) -> Type) -> Type | answers(): ((n) => up(true)) end

        def whole(A: Type, e: Wide(A)) -> Nat =>
            match e | wide() => 1 end;

        def used(A: Type, e: Wide(A), x: A) -> A =>
            match e | wide() => id(@A, x) end;

        def answered(F: (Nat) -> Type, e: Answers(F)) -> Nat =>
            match e | answers() => 1 end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("x: A) -> A", "x: A) -> Bool")])
    .by_elaborator_in("/used", |error| matches!(error, Error::TypeMismatch { .. }));
}

// Two functions that answer alike at every argument may be one, so an arm tells none apart by how they are written. `c0` and `c1` over a type with no value answer alike nowhere asked, and a program that takes such functions as equal would prove `False` where the match had no arm; applied, the two constructors are two values.
#[test]
fn two_functions_of_two_constructors_are_not_told_apart() {
    control(
        r#"
        use /std/{Eq, Nat}
        use /std/Bool/{False}

        induct Empty: Type end
        induct T: Type | c0(Nat) | c1(Nat) end

        def apart(x: Nat, e: Eq()(T/c0(x), T/c1(x))) -> False => match e end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("| c0(Nat) | c1(Nat) end", "| c0(Empty) | c1(Empty) end"),
        (
            "x: Nat, e: Eq()(T/c0(x), T/c1(x))",
            "e: Eq()((x: Empty) => T/c0(x), (x: Empty) => T/c1(x))",
        ),
    ])
    .by_elaborator_in("/apart", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// A value a function answers is no part of what holds the function: over a type with no value, `(_: Empty) => n` is every function there is, so `n` may be `su((_: Empty) => n)`, and a `size` that counts what holds a function says nothing of it. Held outright, `n` is never `su(n)`, by its size.
#[test]
fn a_value_inside_a_function_is_no_part_of_what_holds_it() {
    control(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{False}

        induct Empty: Type end
        induct N: Type | ze() | su(N) end

        def size(n: N) -> Nat => match n | ze() => 0 | su(m) => size(m) + 1 end;

        def acyclic(n: N, e: Eq()(n, N/su(n))) -> False => match Eq/cong(size, e) end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("| su(N) end", "| su((Empty) -> N) end"),
        ("su(m) => size(m) + 1", "su(_) => 1"),
        ("N/su(n)", "N/su((_: Empty) => n)"),
    ])
    .by_elaborator_in("/acyclic", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// What a function answers may hold the function, cut down to the types of a lower level: `g(C, c((A, a) => g(A, a)))` is typed, and is `c((A, a) => g(A, a))` where `g` hands back what it is given. So an equation between the two holds of some function, and its arm is owed; left out, `id` and `Eq/refl()` would prove `False`. It is so where what is quantified over is a family of types as where it is a type.
#[test]
fn an_arm_is_owed_where_a_function_may_answer_what_holds_it_cut_down() {
    for (over, first, at) in [
        ("A: Type, a: A", "A", "C"),
        ("A: (Nat) -> Type, a: A(0)", "A(0)", "(_) => C"),
    ] {
        control(
            &fill!(
                r#"
        use /std/{Nat, Eq}
        use /std/Bool/{False}

        induct C: Type | c(f: (${over}) -> ${first}) end

        def id(${over}) -> ${first} => a;

        def held: Eq()(id(${at}, C/c((A, a) => id(A, a))), C/c((A, a) => id(A, a))) = Eq/refl();

        /std/print("ok")
        "#,
                over,
                first,
                at
            ),
            b"ok",
        )
        .refused(&[(
            "/std/print",
            &fill!(
                r#"def no(g: (${over}) -> ${first}, h: Eq()(g(${at}, C/c((A, a) => g(A, a))), C/c((A, a) => g(A, a)))) -> False => match h end;

        def boom: False = no(id, held);

        /std/print"#,
                over,
                first,
                at
            ),
        )])
        .by_elaborator_in("/no", |error| {
            matches!(error, Error::MatrixUncovered { .. })
        });
    }
}

/// Two values of one length are solved to one another under a match on a call that names them both: the value names no such call, so what the call is known to be is not read of it.
#[test]
fn a_variable_is_solved_under_a_call_that_names_it() {
    let over = |claim: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq, Option}
            induct Two: (Nat) -> Type | a(n: Nat): (n) | b(n: Nat): (n) end
            def sum(x: Nat, y: Nat) -> Two(x + y) => Two/a(x + y);
            induct Stack: (Nat) -> Type | nil(): (0) | push(n: Nat, s: Stack(n)): (n + 1) end
            def size(n: Nat, s: Stack(n)) -> Nat => match s | nil() => 0 | push(k, t) => size(k, t) + 1 end;
            pub def f(n: Nat, x: Stack(n), y: Stack(n), z: Stack(n), q: Eq()(Option/some(x), Option/some(y))) -> Eq()(x, ${claim}) =>
                match sum(size(n, x), size(n, y))
                | a(_) => match q | refl() => Eq/refl() end
                | b(_) => match q | refl() => Eq/refl() end
                end;
            /std/print("ok")
            "#,
            claim
        )
    };

    assert_eq!(run(&over("y")), b"ok");
    let refusal = error(&over("z"));
    assert!(refusal.starts_with("type mismatch"), "{refusal}");
}

/// So many calls, each held to a case whose part is solved to a part of the next, and the last to one of the first: the equation that would close them is left standing, where each reading through the ring would go round until the budget ends it. The variable it is of names none of the calls, and none of them names it.
#[test]
fn a_solution_that_closes_a_ring_of_calls_is_left_standing() {
    for calls in 1..=3 {
        let over = |claim: &str| {
            let each = |line: fn(usize, usize) -> String| {
                (0..calls)
                    .map(|call| line(call, (call + 1) % calls))
                    .collect::<Vec<_>>()
            };
            let declared = each(|call, _| {
                format!(
                    "def f{call}(n: Nat) -> Nat => match n | 0 => {} | i + 1 => i end;",
                    call + 3
                )
            })
            .join("\n");
            let told = each(|call, next| {
                format!(
                    "e{call}: (b: Nat, p: Eq()(f{call}(k), b + 1)) -> Eq()(b, pred(f{next}(x))),"
                )
            })
            .join(" ");
            let matched = each(|call, _| format!("match f{call}(k) | 0 => 0 | p{call} + 1 => match e{call}(p{call}, Eq/refl()) | refl() =>")).join(" ");
            let ends = "end end ".repeat(calls);
            fill!(
                r#"
                use /std/{Nat, Eq}
                def pred(n: Nat) -> Nat => match n | 0 => 0 | i + 1 => i end;
                ${declared}
                pub def held(k: Nat, x: Nat, ${told} q: Eq()(k + 1, x + 1)) -> Nat =>
                    ${matched} match q | refl() => let _: Eq()(${claim}) = Eq/refl(); 0 end ${ends};
                /std/print("ok")
                "#,
                declared,
                told,
                matched,
                claim,
                ends
            )
        };

        assert_eq!(run(&over("pred(f0(k)) + 0, pred(f0(k))")), b"ok", "{calls}");
        let refusal = error(&over("f0(k), f0(k) + 1"));
        assert!(refusal.starts_with("type mismatch"), "{calls}\n{refusal}");
    }
}

/// A call can drop a local it is made at, so it is met by a call at another: what a value reads is told by what is called, and not by every local of the call.
#[test]
fn a_call_that_drops_a_local_is_met_without_it() {
    let program = r#"
        use /std/{Nat, Eq}
        def drop(n: Nat, _m: Nat) -> Nat => match n | 0 => 3 | i + 1 => i end;
        def down(n: Nat) -> Nat => match n | 0 => 0 | i + 1 => i end;
        def pick(c: Nat, x: Nat, y: Nat) -> Nat => match c | 0 => x | _ + 1 => y end;
        pub def f(
            k: Nat, m: Nat, c: Nat,
            e: (x: Nat, p: Eq()(drop(k, m), x + 1)) -> Eq()(x, pick(c, down(drop(k, 0)), down(drop(k, 0)))),
        ) -> Nat =>
            match drop(k, m)
            | 0 => 0
            | x + 1 =>
                match e(x, Eq/refl())
                | refl() => match c | 0 => let _: Eq()(x + 0, x) = Eq/refl(); 0 | _ + 1 => 0 end
                end
            end;
        /std/print("ok")
    "#;

    assert_eq!(run(program), b"ok");
}

/// A match on an equation that would lead its variable back to itself, by way of a call an arm around holds to its case, leaves the equation standing in its arm: what it says is still proved there, nothing it does not say is, and neither spends the budget. The call is met through a definition, in an arm of one, and through the field of a pair of a `let`.
#[test]
fn a_match_that_would_tie_a_circle_leaves_its_equation_to_its_arm() {
    for (matched, solved) in [
        ("both(y, g).0", "g(y)"),
        ("pick(c, y, g)", "pick(c, y, g)"),
        ("p.0", "y"),
    ] {
        let over = |claim: &str| {
            fill!(
                r#"
                use /std/{Nat, Bool, Eq}
                def low(n: Nat) -> Nat => match n | 0 => 0 | j + 1 => j end;
                def less(m: Bool, n: Nat) -> Nat => match m | true => low(n) | false => 0 end;
                def both(y: Nat, g: (Nat) -> Nat) -> {Nat, Nat} => (g(y), 0);
                def pick(c: Bool, y: Nat, g: (Nat) -> Nat) -> Nat => match c | true => g(y) | false => 1 end;
                pub def f(c: Bool, m: Bool, y: Nat, g: (Nat) -> Nat, all: (a: Nat, b: Nat) -> Eq()(a, b)) -> Nat =>
                    let p = (y, 0);
                    match ${matched}
                    | 0 => 0
                    | k + 1 =>
                        match all(k, less(m, ${solved}))
                        | refl() => match m | true => let _: Eq()(k, ${claim}) = Eq/refl(); 0 | false => 0 end
                        end
                    end;
                /std/print("ok")
                "#,
                matched,
                solved,
                claim = claim.replace("${solved}", solved)
            )
        };

        assert_eq!(run(&over("low(${solved})")), b"ok", "{matched}");
        let refusal = error(&over("low(${solved}) + 1"));
        assert!(refusal.starts_with("type mismatch"), "{matched}\n{refusal}");
    }
}

/// So does a match on a value of any other family, of one case or of two, the variable its case would solve being handed over in its place.
#[test]
fn a_match_on_a_value_that_would_tie_a_circle_leaves_its_index_standing() {
    for (family, cases, arms) in [
        ("Same", "same(a: Nat): (a, a)", "same(_) => ${arm}"),
        (
            "Either",
            "one(a: Nat): (a, a) | two(a: Nat): (a, a)",
            "one(_) => ${arm} | two(_) => ${arm}",
        ),
    ] {
        let over = |claim: &str| {
            let arm =
                format!("match m | true => let _: Eq()({claim}) = Eq/refl(); 0 | false => 0 end");
            fill!(
                r#"
                use /std/{Nat, Bool, Eq}
                def low(n: Nat) -> Nat => match n | 0 => 0 | j + 1 => j end;
                def less(m: Bool, n: Nat) -> Nat => match m | true => low(n) | false => 0 end;
                induct ${family}: (Nat, Nat) -> pub Type | ${cases} end
                pub def f(m: Bool, y: Nat, g: (Nat) -> Nat, all: (a: Nat, b: Nat) -> ${family}(a, b)) -> Nat =>
                    match g(y) | 0 => 0 | k + 1 => match all(k, less(m, g(y))) | ${arms} end end;
                /std/print("ok")
                "#,
                family,
                cases,
                arms = arms.replace("${arm}", &arm)
            )
        };

        assert_eq!(run(&over("k, low(g(y))")), b"ok", "{family}");
        let refusal = error(&over("k, low(g(y)) + 1"));
        assert!(refusal.starts_with("type mismatch"), "{family}\n{refusal}");
    }
}
