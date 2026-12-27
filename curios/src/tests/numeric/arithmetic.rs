//! Which arithmetic the totality analysis grades: a root that descends on a guard between two computed values stays folded in a type, `log2` halves under a guard and is accepted, and `gcd` and `sqrt` recurse on well-founded `<` and are accepted. What those functions compute is `/std/Nat`'s own tests'.

use crate::test_support::*;

// Newton's iteration, written as a recursion of its own, descends on a comparison of two computed values, which the totality analysis does not grade, so it is retained as a partial program and withheld from both checkers: a proposition over it forms and stands as written, and `qed` is no proof of it. `log2` halves under a guard, which the arithmetic rung reads as a decrease, and `gcd` and the same iteration in `/std` recurse through `/std/Nat/descend`, whose descent is its bound's, so the same position accepts all three.
#[test]
fn a_root_on_no_measure_stays_folded_in_a_type_and_the_library_s_arithmetic_is_accepted() {
    let refused = r#"
        use /std/{Nat, Str}
        use /std/Bool/{True, Holds}
        let root(n: Nat, x: Nat) -> Nat =>
            match x
            | 0 => 0
            | xp + 1 =>
                let y = (x + n / (xp + 1)) / 2;
                match y < x | true => root(n, y) | false => x end
            end;
        let claim(h: Holds(root(16, 8) <= 4)) -> Nat => 0;
        /std/print(Nat/to_str(claim(True/qed())))
        "#;
    let refusal = error(refused);
    assert!(
        refusal.contains("type mismatch")
            && refusal.contains("is kept folded")
            && !refusal.contains("not known to terminate"),
        "{refusal}"
    );

    let accepted = r#"
        use /std/{Nat, Str}
        use /std/Bool/{True, Holds}
        let halved: Holds(Nat/log2(1024) <= 10) = True/qed();
        let divided: Holds(Nat/gcd(4, 6) <= 2) = True/qed();
        let rooted: Holds(Nat/sqrt(16) <= 4) = True/qed();
        /std/print("ok")
        "#;
    assert_eq!(run(accepted), b"ok");
}
