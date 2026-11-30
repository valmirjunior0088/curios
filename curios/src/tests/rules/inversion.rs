//! Index inversion as one problem: what an arm learns from its index equations, solved in order over one set of flexible variables, and what it may not learn.

use {super::test_support::*, crate::test_support::*, curios_elab::Error};

// A variable forced twice is one equation between its two forcings. `refl()` forces its binder at `some(x)` and at `some(y)`, and the second, read through the first, is `some(y) ~ some(x)`, which injectivity takes apart, refining `y` to `x`. The refusal claims `y + 1`, which that solution does not give.
#[test]
fn a_variable_forced_twice_is_one_equation_between_its_forcings() {
    control(
        r#"
        use /std/{Nat, Eq, Option};

        let injective(@x: Nat, @y: Nat, e: Eq()(Option/some(x), Option/some(y))) -> Eq()(x, y) =>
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
        use /std/{Nat, Eq};

        induct Two: (Nat, Nat) -> Type
        | mk(z: Nat, w: Nat): (z + 1, w + 1)
        end

        let same(@n: Nat, t: Two(n, n)) -> Nat =>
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
        use /std/{Eq, List};
        use /std/List/{Member};

        let head_is(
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

// Two words solve nothing where neither starts with a known element: `[..c, ..a] ~ [..d, ..b]` does not say `a = b`, the lengths of `c` and `d` being unknown. The control cancels a known head and learns the tails are one.
#[test]
fn a_word_with_no_known_element_at_its_head_is_not_taken_apart() {
    control(
        r#"
        use /std/{Nat, Eq, List};

        let tails(@x: Nat, @y: Nat, @a: List(Nat), @b: List(Nat), e: Eq()([x, ..a], [y, ..b])) -> Eq()(a, b) =>
            match e | refl() => Eq/refl() end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "@x: Nat, @y: Nat, @a: List(Nat), @b: List(Nat), e: Eq()([x, ..a], [y, ..b])",
        "@c: List(Nat), @d: List(Nat), @a: List(Nat), @b: List(Nat), e: Eq()([..c, ..a], [..d, ..b])",
    )])
    .by_elaborator_in("/tails", |error| matches!(error, Error::TypeMismatch { .. }));
}

// An equation that stands undecided does not take its siblings with it. `f(a) ~ f(z)` holds of an opaque `f` whatever `a` and `z` are, so it decides nothing, while `n ~ z` beside it in the same tuple refines `n`. The refusal claims what only the undecided component could say.
#[test]
fn an_undecided_component_leaves_its_siblings_solved() {
    control(
        r#"
        use /std/{Nat, Eq};

        induct Paired(f: (Nat) -> Nat): ({Nat, Nat}) -> Type
        | mk(z: Nat): ((z, f(z)))
        end

        let second(@f: (Nat) -> Nat, @a: Nat, @n: Nat, p: Paired(f)((n, f(a)))) -> Nat =>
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
        use /std/{Nat, Eq};

        induct Single: (Nat) -> Type
        | mk(z: Nat): (z)
        end

        let first(p: {Nat, Nat}, s: Single(p.0)) -> Nat =>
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
        use /std/{Eq};

        pub induct Tree: pub Type
        | leaf()
        | node(Tree)
        end

        pub induct Box(m: Tree): (Tree) -> pub Type
        | mk(): (Tree/node(m))
        end

        pub let g(p: {Tree, Tree}, b: (t: Tree) -> Box(p.0)(t)) -> Tree =>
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
        use /std/{Eq};

        pub induct Tree: pub Type
        | leaf()
        | node(Tree)
        end

        pub induct Box(m: Tree): (Tree) -> pub Type
        | mk(): (Tree/node(m))
        end

        pub let g(f: (Tree) -> Tree, p: Tree, b: (t: Tree) -> Box(f(p))(t)) -> Tree =>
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
        use /std/{Eq, List, Nat};

        induct Box(m: List(Nat)): (List(Nat)) -> Type
        | mk(z: List(Nat), e: Eq()(m, [2, ..z])): (z)
        end

        let g(m: List(Nat), b: Box(m)([1, ..m])) -> Nat =>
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

// The cycle rule over a successor: `n` is refined to the binder `z`, and the second position is `n + 1 ~ z`, a variable against a positive floor over a sum that holds it, which no natural is. So the match needs no arm. The refusal forces `n` to itself, which is reachable.
#[test]
fn a_natural_met_against_its_own_successor_is_impossible() {
    control(
        r#"
        use /std/{Nat, Eq};

        let never(@n: Nat, e: Eq()(n, n + 1)) -> Nat => match e end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("e: Eq()(n, n + 1)", "e: Eq()(n, n)")])
    .by_elaborator_in("/never", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// The cycle rule over a word: a list that spells out an element and holds `l` as a stretch is longer than `l`. The refusal puts a stretch of unknown length in the element's place, which may be empty.
#[test]
fn a_list_met_against_a_longer_list_holding_it_is_impossible() {
    control(
        r#"
        use /std/{Nat, Eq, List};

        let never(@l: List(Nat), @m: List(Nat), e: Eq()(l, [1, ..l])) -> Nat => match e end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("e: Eq()(l, [1, ..l])", "e: Eq()(l, [..m, ..l])")])
    .by_elaborator_in("/never", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// The cycle rule beneath a constructor: `t` is a proper part of `node(t, t)`, and no finite tree is. The refusal puts an opaque function's value in its place, which may be `t` itself.
#[test]
fn a_tree_met_against_a_tree_holding_it_is_impossible() {
    control(
        r#"
        use /std/{Nat, Eq};

        induct Tree: Type
        | leaf()
        | node(Tree, Tree)
        end

        let never(@f: (Tree) -> Tree, @t: Tree, e: Eq()(t, Tree/node(t, t))) -> Nat => match e end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("e: Eq()(t, Tree/node(t, t))", "e: Eq()(t, f(t))")])
    .by_elaborator_in("/never", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// A proposition's constructor breaks the chain: irrelevance makes `wrap(p)` one value with `p`, so the case is reachable and its arm is owed. The refusal leaves it out.
#[test]
fn a_proof_met_against_a_constructor_holding_it_is_reachable() {
    control(
        r#"
        use /std/{Nat, Eq};

        induct Wrap: Prop
        | wrap(Wrap)
        end

        let owed(@p: Wrap, e: Eq()(p, Wrap/wrap(p))) -> Nat => match e | refl() => 0 end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("match e | refl() => 0 end", "match e end")])
    .by_elaborator_in("/owed", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// An equation the unifier leaves standing, `g(n)` against `g(m) + 1`, keeps a case's type apart from its scrutinee's: in its own arm `h` is `refl` at `Eq()(g(n), g(n))`, the type the certifier binds it at, and it is typed there by the elaborator too, so handed back where the type it was declared at is expected it is refused where it stands. The control hands back a second hypothesis of that type, which the arm re-types by nothing.
#[test]
fn a_scrutinee_is_typed_in_its_own_arm_as_its_case_is() {
    control(
        r#"
        use /std/{Nat, Eq};

        let kept(g: (Nat) -> Nat, n: Nat, m: Nat, h: Eq()(g(n), g(m) + 1), k: Eq()(g(n), g(m) + 1)) -> Eq()(g(n), g(m) + 1) =>
            match h | refl() => k end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("refl() => k", "refl() => h")])
    .by_elaborator_in("/kept", |error| {
        matches!(error, Error::TypeMismatch { inferred, .. } if pinned(inferred) == "/std/Eq/Eq(Nat)(g(n), g(n))")
    });
}

// The facts read a scrutinee in its own arm at the type it has there, so a bound asked in the arm is proved from a hypothesis that states it, and never from the equation the scrutinee was declared at, a proof the certifier would be handed at another type. The control's second hypothesis states the equation; with it stating nothing, the bound is refused where it is asked.
#[test]
fn a_bound_in_an_arm_follows_from_no_equation_its_scrutinee_was_declared_at() {
    control(
        r#"
        use /std/{Nat, Eq, Bool, prove};

        let below(g: (Nat) -> Nat, n: Nat, m: Nat, h: Eq()(g(n), g(m) + 1), k: Eq()(g(n), g(m) + 1)) -> Bool/Holds(g(m) <= g(n)) =>
            match h | refl() => prove() end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("k: Eq()(g(n), g(m) + 1)", "k: Eq()(n, n)")])
    .by_elaborator_in("/below", |error| {
        matches!(error, Error::UndischargedBound { .. })
    });
}

// Two literals of one structure are one value exactly where their fields are, as two tuples are: `P { x = u, y = v } ~ P { x = 1, y = 2 }` refines `u` to `1` and `v` to `2`. The refusal claims what only the other field could say.
#[test]
fn a_struct_literal_is_taken_apart_field_by_field() {
    control(
        r#"
        use /std/{Nat, Eq};

        struct P: Type { x: Nat, y: Nat }

        let first(u: Nat, v: Nat, h: Eq()(P { x = u, y = v }, P { x = 1, y = 2 })) -> Eq()(u, 1) =>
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

// The cycle rule beneath a struct literal: `w` is a proper part of `W { next = Option/some(w) }`, and no finite record is. The refusal puts an opaque function's value in its place, which may be `w` itself.
#[test]
fn a_record_met_against_a_literal_holding_it_is_impossible() {
    control(
        r#"
        use /std/{Nat, Eq, Option};

        struct W: Type { next: Option(W) }

        let never(@f: (W) -> W, @w: W, e: Eq()(w, W { next = Option/some(w) })) -> Nat => match e end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("e: Eq()(w, W { next = Option/some(w) })", "e: Eq()(w, f(w))")])
    .by_elaborator_in("/never", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// A field read an index equation names is solved as a variable is: a struct pattern binds projections, so `a.x` is the only name a field has, and a `refl()` match on `Eq()(a.x, b.x)` refines `b.x` to `a.x` as one on `Eq()(n, m)` refines `m` to `n`. So two records are one by a match for each field, at a struct as at a tuple, a hypothesis that equates a field is used by a match on it, and a field at `Type` takes the type it is equated with. Each refusal drops one match, and what rested on it is refused where it is written.
#[test]
fn a_field_read_an_index_equation_names_is_solved() {
    let control = control(
        r#"
        use /std/{Nat, Eq};
        use /std/Bool/{True, Holds};

        struct P: Type { x: Nat, y: Nat }

        struct Any: Type { T: Type, v: T }

        let fields(a: P, b: P, hx: Eq()(a.x, b.x), hy: Eq()(a.y, b.y)) -> Eq()(a, b) =>
            let refl() = hx;
            let refl() = hy;
            Eq/refl();

        let pair(a: {Nat, Nat}, b: {Nat, Nat}, h0: Eq()(a.0, b.0), h1: Eq()(a.1, b.1)) -> Eq()(a, b) =>
            let refl() = h0;
            let refl() = h1;
            Eq/refl();

        let three(p: P, h: Eq()(p.x, 3)) -> Holds(p.x == 3) =>
            let refl() = h;
            True/qed();

        let any(a: Any, e: Eq()(a.T, Nat)) -> Nat =>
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

// A field read met against a value that holds it as a proper part is the cycle rule's clash: a list field met against a longer list holding it, as `l` met against `[1, ..l]`, so the match needs no arm. The refusal holds another record's field there, which may be anything.
#[test]
fn a_field_read_met_against_a_longer_list_holding_it_is_impossible() {
    control(
        r#"
        use /std/{Nat, Eq, List};

        struct L: Type { l: List(Nat) }

        let never(p: L, q: L, h: Eq()(p.l, [1, ..p.l])) -> Nat => match h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("h: Eq()(p.l, [1, ..p.l])", "h: Eq()(p.l, [1, ..q.l])")])
    .by_elaborator_in("/never", |error| {
        matches!(error, Error::MatrixUncovered { .. })
    });
}

// A root solved after one of its fields turns that field's equation into one between the solution's field and the value: `p.x` is equated with `3`, then `p` is solved to a literal whose `x` is `5`, and `5 ~ 3` clashes, so the match needs no arm. The refusal's literal holds `3` there, and the case is reachable.
#[test]
fn a_root_solved_after_its_field_holds_the_literals_field_to_the_value() {
    control(
        r#"
        use /std/{Nat, Eq};

        struct P: Type { x: Nat, y: Nat }

        let never(p: P, h: Eq()((p.x, p), (3, P { x = 5, y = 0 }))) -> Nat => match h end;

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
        use /std/{Nat, Eq};

        struct P: Type { x: Nat, y: Nat }

        let id(p: P) -> P => p;

        let onward(p: P, q: P, r: P, e: Eq()(p.x, q.x), f: Eq()(q.x, r.x)) -> Eq()(id(p).x, r.x) =>
            let refl() = e;
            let refl() = f;
            Eq/refl();

        let backward(p: P, q: P, r: P, e: Eq()(p.x, q.x), f: Eq()(q.x, r.x)) -> Eq()(id(p).x, r.x) =>
            let refl() = f;
            let refl() = e;
            Eq/refl();

        let beneath(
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
        "let refl() = e;\n            let refl() = f;\n            Eq/refl();\n\n        let backward",
        "let refl() = e;\n            let _ = f;\n            Eq/refl();\n\n        let backward",
    )])
    .by_elaborator_in("/onward", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A case's binder is solved to an index that names an argument of the scrutinee: an arm on `f(n)` is in the case `box(@k)` with `k` the `h(n)` its type states, whatever `f` is applied to, as an arm on a hypothesis is. The scrutinee's own equation leads from `n` to `k`, and is recorded once the case is solved, which is when the certifier assumes it. The refusals claim another index and another argument's.
#[test]
fn a_case_is_solved_before_its_scrutinee_is_recorded() {
    let control = control(
        r#"
        use /std/{Nat, Eq};

        induct Box: (Nat) -> Type
        | box(@k: Nat): (k)
        end

        let size(@k: Nat, b: Box(k)) -> Nat => match b | box(@j) => j end;

        let equated(n: Nat, m: Nat, g: (Nat) -> Nat, f: (Nat) -> Eq()(g(n), m)) -> Eq()(g(n), m) =>
            match f(n) | refl() => Eq/refl() end;

        let sized(n: Nat, m: Nat, h: (Nat) -> Nat, f: (k: Nat) -> Box(h(k))) -> Eq()(size(f(n)), h(n)) =>
            match f(n) | box() => Eq/refl() end;

        /std/print("ok")
        "#,
        b"ok",
    );
    for to in [
        "-> Eq()(size(f(n)), h(n) + 1) =>",
        "-> Eq()(size(f(n)), h(m)) =>",
        "-> Eq()(size(f(n)), n) =>",
    ] {
        control
            .refused(&[("-> Eq()(size(f(n)), h(n)) =>", to)])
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
        use /std/{Nat, Eq};
        use /std/Bool/{Holds};
        use /std/ops/{Eql};

        struct D: Type { nanos: Nat, other: Nat }

        let by_law(a: D, b: D, h: Holds(a.nanos == b.nanos)) -> Eq()(a.nanos, b.nanos) =>
            match Eql/eq(a.nanos, b.nanos, h) | refl() => Eq/refl() end;

        let by_parameter(a: D, b: D, f: (a: D, b: D) -> Eq()(a.nanos, b.nanos)) -> Eq()(a.nanos, b.nanos) =>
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
        use /std/{Bool, Eq};
        use /std/Bool/{Holds};
        use /std/ops/{Eql};

        struct S: Type { f0: Bool, f1: Bool }

        let inferred(l: (@A: Type, x: A, y: A) -> Eq()(x, y), a: S, b: S) -> Eq()(a, b) =>
            let refl() = l(a.f0, b.f0);
            let refl() = l(a.f1, b.f1);
            Eq/refl();

        let written(l: (@A: Type, x: A, y: A) -> Eq()(x, y), a: S, b: S) -> Eq()(a, b) =>
            let refl() = l(@Bool, a.f0, b.f0);
            let refl() = l(@Bool, a.f1, b.f1);
            Eq/refl();

        let law(a: S, b: S, p: Holds(a.f0 == b.f0), q: Holds(a.f1 == b.f1)) -> Eq()(a, b) =>
            let refl() = Eql/eq(a.f0, b.f0, p);
            let refl() = Eql/eq(a.f1, b.f1, q);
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
            "let refl() = Eql/eq(a.f1, b.f1, q);",
            "let _ = Eql/eq(a.f1, b.f1, q);",
            "/law",
        ),
    ] {
        control
            .refused(&[(from, to)])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// Two fields of one root are not solved against each other: the value would name the root its read stands on, which the occurs check refuses, and the equation stands aside, so the arm learns nothing of it. The control reads two records, one field refined to the other.
#[test]
fn two_fields_of_one_root_stand_aside() {
    control(
        r#"
        use /std/{Nat, Eq};

        let apart(p: {Nat, Nat}, q: {Nat, Nat}, h: Eq()(p.0, q.1)) -> Eq()(p.0, q.1) =>
            let refl() = h;
            Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "let apart(p: {Nat, Nat}, q: {Nat, Nat}, h: Eq()(p.0, q.1)) -> Eq()(p.0, q.1) =>",
        "let apart(p: {Nat, Nat}, q: {Nat, Nat}, h: Eq()(p.0, p.1)) -> Eq()(p.0, p.1) =>",
    )])
    .by_elaborator_in("/apart", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A field equation is assumed in its own arm and read nowhere else: under the `true` arm's match on `h`, `k(p)` reduces to `1` by the equation, and the `false` arm, elaborated after it, reads `k(p)` as no spelling settled and no reduct remembered there left it. The refusal claims the `true` arm's fact in the `false` arm.
#[test]
fn a_field_equation_is_read_in_its_own_arm_alone() {
    control(
        r#"
        use /std/{Nat, Eq, Bool};

        struct P: Type { x: Nat, y: Nat }

        let k(p: P) -> Nat => match p.x | 3 => 1 | _ => 0 end;

        let local(p: P, b: Bool, h: Eq()(p.x, 3)) -> Nat =>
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

// A recursion whose descent only a field equation shows is not graded as descending: the size order reads what reduction took apart and nothing an inversion concluded, so `p.x`, which the arm's match equates with `j`, is no value below `n`. The control's call names `j` itself. `curios-cert`'s `calls::tests::graded::a_field_read_an_inversion_equated_is_no_descent` holds the certifier's graded reading to the same.
#[test]
fn a_recursion_only_a_field_equation_shows_descending_is_refused() {
    control(
        r#"
        use /std/{Nat, Eq};
        use /std/Bool/{True};

        struct P: Type { x: Nat, y: Nat }

        let g(n: Nat, p: P, e: (m: Nat) -> Eq()(p.x, m)) -> True =>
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
    .refused(&[("g(j, p, e)", "g(p.x, p, e)")])
    .by_elaborator_in("/g", |error| {
        matches!(error, Error::PartialInErasedPosition { .. })
    });
}

// A report writes a term inside an arm as a program writes it there, under the field equations the arm assumes: under `h`'s match, `k(p)` reduces to `1` by the field equation `p.x = 3`, which no fact in scope states, so the bound `one` asks is filled again where the reader stands and left out of what the report shows. Mutation-checked: with the arm entered for the report without its field equations, the report spells the bound, `one(k(p), @/std/Bool/True/qed())`.
#[test]
fn a_report_writes_an_arm_under_the_field_equations_it_assumes() {
    let report = error(
        r#"
        use /std/{Nat, Eq};
        use /std/Bool/{Holds};

        struct P: Type { x: Nat, y: Nat }

        let k(p: P) -> Nat => match p.x | 3 => 1 | _ => 0 end;

        let one(n: Nat, @_: Holds(n == 1)) -> Nat => n;

        let shown(p: P, h: Eq()(p.x, 3)) -> Nat =>
            let _: Eq()(match h | refl() => one(k(p)) end, 2) = Eq/refl();
            0;

        /std/print("ok")
        "#,
    );

    assert!(
        report.contains("match h | refl(@_) => one(k(p)) end, 2)"),
        "{report}"
    );
}

// The report re-enters the arm of a match on a call as it was typed: the case is solved before its scrutinee is recorded there too, so `q.x` is `p.x` in the arm on `f(p, q)`, the bound `same` asks is filled again where the reader stands, and the report leaves it out. Mutation-checked: with the arm entered for the report recording its scrutinee first, neither field is solved and the report spells the bound.
#[test]
fn a_report_enters_the_arm_of_a_match_on_a_call_as_it_was_typed() {
    let report = error(
        r#"
        use /std/{Nat, Eq};
        use /std/Bool/{Holds};

        struct P: Type { x: Nat, y: Nat }

        let same(n: Nat, m: Nat, @_: Holds(n == m)) -> Nat => n;

        let shown(p: P, q: P, f: (p: P, q: P) -> Eq()(p.x, q.x)) -> Nat =>
            let _: Eq()(match f(p, q) | refl() => same(p.x, q.x) end, 2) = Eq/refl();
            0;

        /std/print("ok")
        "#,
    );

    assert!(
        report.contains("match f(p, q) | refl(@_) => same(p.x, q.x) end, 2)"),
        "{report}"
    );
}
