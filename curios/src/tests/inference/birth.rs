//! What is judged of a metavariable is judged where it was born.
//!
//! A metavariable holds the frames it was born under, and a solution's check stands on them where it is made elsewhere: each guard in the frame it was registered in, so a guard read under another is read under it there as it is where the metavariable was born, and nothing of the arm the judgment is made in is read.

use {crate::test_support::*, curios_common::fill};

/// An implicit born under two guards is solved from an arm inside them. `same`'s `w` is born where the inner guard, read under the outer, is `y <= z`, and is solved inside the arm of `b`: its candidate holds the proof of `y <= z`, which checks where `w` was born, the inner guard under the outer. With the birth's guards registered again in one frame the inner one said nothing there, and the call was refused where `same(r)` compiled; it was refused the same from the arm of another guard, and compiled under one guard.
#[test]
fn an_implicit_born_under_two_guards_is_solved_from_an_arm_inside() {
    let output = run(r#"
        use /std/{Eq, Bool, Nat, print}
        use /std/Bool/{Holds}

        def p(x: Nat) -> Bool => x % 2 == 0;
        def q(c: Bool, y: Nat) -> Nat => match c | true => y | false => 0 end;

        struct Le(z: Nat): Type {
            low: Nat,
            @ok: Holds(low <= z),
        }

        def same(@z: Nat, @w: Le(z), e: Eq(@Le(z))(w, w)) -> Nat => w.low;

        def where_born(x: Nat, y: Nat, z: Nat) -> Nat =>
            match p(x)
            | true =>
                match q(p(x), y) <= z
                | true => let r: Eq(@Le(z))(Le { low = y }, Le { low = y }) = Eq/refl(); same(r)
                | false => 0
                end
            | false => 0
            end;

        def from_an_arm(x: Nat, y: Nat, z: Nat, b: Bool) -> Nat =>
            match p(x)
            | true =>
                match q(p(x), y) <= z
                | true =>
                    let r: Eq(@Le(z))(Le { low = y }, Le { low = y }) = Eq/refl();
                    same(match b | true => r | false => r end)
                | false => 0
                end
            | false => 0
            end;

        def from_a_guards_arm(x: Nat, y: Nat, z: Nat, k: Nat) -> Nat =>
            match p(x)
            | true =>
                match q(p(x), y) <= z
                | true =>
                    let r: Eq(@Le(z))(Le { low = y }, Le { low = y }) = Eq/refl();
                    same(match p(k) | true => r | false => r end)
                | false => 0
                end
            | false => 0
            end;

        def under_one_guard(y: Nat, z: Nat, b: Bool) -> Nat =>
            match y <= z
            | true =>
                let r: Eq(@Le(z))(Le { low = y }, Le { low = y }) = Eq/refl();
                same(match b | true => r | false => r end)
            | false => 0
            end;

        print(Nat/to_str(
            where_born(2, 1, 3)
                + from_an_arm(2, 1, 3, true)
                + from_a_guards_arm(2, 1, 3, 4)
                + under_one_guard(1, 3, true)))
        "#);

    assert_eq!(output, b"4");
}

// An implicit's type may be a sort only where it is met: `F(b)` is stuck once `b`'s binder is gone, and `Type` at `true`.
#[test]
fn an_implicit_whose_type_is_a_sort_only_where_it_is_met_is_solved() {
    assert_eq!(
        typecheck(
            r#"
            use /std/{Bool, Eq, Io, Nat}
            def F(b: Bool) -> Type => match b | true => Type | false => Nat end;
            def omitted(b: Bool, @x: F(b)) -> F(b) => x;
            def at(n: Nat) -> Nat =>
                let t() -> Type => let b = true; omitted(b);
                let keep(@x: t(), e: Eq()(x, x)) -> Nat => 0;
                let e: Eq()(n, n) = Eq/refl();
                keep(e);
            Io/pure(())
            "#
        ),
        Ok(())
    );
}

// An implicit's type may be `Prop` only where it is met, `P(b)` being stuck once `b`'s binder is gone: two variables of such an implicit are proofs of one proposition there, and equal as any two are. The sort reader meets the hole only because `t` is local, an application of a declaration being read by its written codomain, and because `same` is judged before `_u` solves the hole.
#[test]
fn two_variables_of_an_implicit_whose_type_is_prop_only_where_it_is_met_are_equal() {
    assert_eq!(
        typecheck(
            r#"
            use /std/{Bool, Eq, Io, Nat}
            use /std/Bool/{True}
            def P(b: Bool) -> Type => match b | true => Prop | false => Nat end;
            def omitted(b: Bool, @x: P(b)) -> P(b) => x;
            def at(n: Nat) -> Nat =>
                let t() -> Prop => let b = true; omitted(b);
                let same(x: t(), y: t()) -> Eq()(x, y) => Eq/refl();
                let _u: t() = True/qed();
                n;
            Io/pure(())
            "#
        ),
        Ok(())
    );
}

// A function left out is born under `t` and first met under `u`, and its binder is typed there, at `Key(u)`.
#[test]
fn an_implicit_function_is_typed_where_it_is_met() {
    assert_eq!(
        typecheck(
            r#"
            use /std/{Io, Nat}
            struct Tag: pub Type { Nat }
            struct Key(t: Tag): pub Type { Nat }
            struct Fam(t: Tag, k: Key(t)): pub Type { Nat }
            def fam(@t: Tag, k: Key(t)) -> Fam(t, k) => Fam { k.0 };
            def Over(t: Tag, @F: (Key(t)) -> Type) -> Type => (k: Key(t)) -> F(k);
            def both(g: (t: Tag) -> Type, _: (u: Tag) -> g(u)) -> Io({}) => Io/pure(());
            both((t) => Over(t), (u) => (k) => fam(@u, k))
            "#
        ),
        Ok(())
    );
}

// A tuple literal waiting on a hole is taken apart at the sort the hole has where it is met: at `P(true)`, which is `Prop`, into propositions, so a pair of proofs is one and a pair holding a number is refused at the number.
#[test]
fn a_literal_waiting_on_a_hole_is_taken_apart_at_the_sort_it_is_met_at() {
    let program = |literal: &str| {
        fill!(
            r#"
            use /std/{Bool, Io, Nat}
            use /std/Bool/{True}
            def P(b: Bool) -> Type => match b | true => Prop | false => Nat end;
            def omitted(b: Bool, @x: P(b)) -> P(b) => x;
            def at(n: Nat) -> Nat =>
                let t() -> Prop => let b = true; omitted(b);
                let q: t() = ${literal};
                n;
            Io/pure(())
            "#,
            literal
        )
    };

    assert_eq!(typecheck(&program("(True/qed(), True/qed())")), Ok(()));
    let refused = error(&program("(True/qed(), 0)"));
    assert!(
        refused.contains("a type left to inference cannot be `Nat`"),
        "got: {refused}"
    );
}
