//! A hidden argument that is kept is a value the elaborator found, and erasure binds it once in the scope it stands in: a value it shares is written once however many paths lead to it, one bound in an arm or in a function stays there, and two values a program writes apart stay two.

use {
    crate::test_support::*,
    curios_anf::{Atom, Rhs, Statement},
    curios_common::fill,
};

/// `body` as the last of a program over a value indexed by a shape: `twice` doubles the shape, and `weight` counts the tips of the one its hidden argument holds.
fn over_shapes(body: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, print}
        induct Shape: pub Type
        | tip()
        | fork(Shape, Shape)
        end
        struct On(s: Shape): pub Type { it: Nat }
        let seed: On(Shape/tip()) = On { it = 1 };
        let twice(@s: Shape, x: On(s)) -> On(Shape/fork(s, s)) => On { it = x.it };
        let weigh(s: Shape) -> Nat =>
            match s | tip() => 1 | fork(l, r) => weigh(l) + weigh(r) end;
        let weight(@s: Shape, x: On(s)) -> Nat => weigh(s);
        ${body}
        "#,
        body = body
    )
}

/// How many statements of the program erasure makes of `source` bind what `binds` answers for.
fn bound(source: &str, binds: impl Fn(&curios_anf::Module, &Rhs) -> bool) -> usize {
    let module = anf(source);

    module
        .statements()
        .iter()
        .flatten()
        .filter(|statement| match statement {
            Statement::Let { rhs, .. } => binds(&module, rhs),
            _ => false,
        })
        .count()
}

/// How many times the program erasure makes of `source` calls for a fork.
fn forks(source: &str) -> usize {
    bound(source, |module, rhs| match rhs {
        Rhs::Apply {
            callee: Atom::Function(callee),
            ..
        } => {
            let callee = module
                .function(*callee)
                .expect("a call names a function its module holds");
            callee.debug_name.as_deref() == Some("/Shape/fork")
        }
        _ => false,
    })
}

// The fourth call's shape is a fork of a fork of a fork: three values, and seven forks as a tree.
#[test]
fn a_value_the_elaborator_shares_is_bound_once() {
    let source = over_shapes(
        r#"
        let go() -> Nat =>
            let x1 = twice(seed);
            let x2 = twice(x1);
            let x3 = twice(x2);
            let x4 = twice(x3);
            weight(x3) + x4.it;
        print(Nat/to_str(go()))
        "#,
    );

    assert_eq!(forks(&source), 3);
    assert_eq!(run(&source), b"9");
}

// The lambda takes its arguments as a `let` binds its values, by a walk of its own.
#[test]
fn a_hidden_argument_of_a_lambda_applied_where_it_stands_is_bound_once() {
    let source = over_shapes(
        r#"
        let go() -> Nat =>
            let x1 = twice(seed);
            let x2 = twice(x1);
            let x3 = twice(x2);
            ((@s: Shape, x: On(s)) => weigh(s))(x3);
        print(Nat/to_str(go()))
        "#,
    );

    assert_eq!(forks(&source), 3);
    assert_eq!(run(&source), b"8");
}

// The proofs are erased, and the payload the last one is matched for is computed from the index its type states.
#[test]
fn a_payload_an_index_states_is_bound_once() {
    let source = over_shapes(
        r#"
        induct Is: (Shape) -> pub Prop
        | is(@s: Shape): (s)
        end
        let step(@s: Shape, p: Is(s)) -> Is(Shape/fork(s, s)) => Is/is(@Shape/fork(s, s));
        let go() -> Nat =>
            let p1 = step(Is/is(@Shape/tip()));
            let p2 = step(p1);
            let p3 = step(p2);
            match p3 | is(@s) => weigh(s) end;
        print(Nat/to_str(go()))
        "#,
    );

    assert_eq!(forks(&source), 3);
    assert_eq!(run(&source), b"8");
}

// A pair's dictionary is a call handed its parts' own, so a pair of one pair twice at every level has a dictionary whose tree doubles: each level adds one call.
#[test]
fn a_dictionary_the_elaborator_shares_is_built_once() {
    let program = |levels: usize| {
        let mut lines = String::from("let x0 = 1;\n");
        for level in 1..=levels {
            let below = level - 1;
            lines.push_str(&fill!(
                "let x${level} = Pair { x = x${below}, y = x${below} };\n",
                level = level,
                below = below
            ));
        }

        fill!(
            r#"
            use /std/{Nat, print}
            pub concept Size(A: Type): pub Type { size(A) -> Nat }
            pub struct Pair(A: Type, B: Type): pub Type { x: A, y: B }
            satisfy Size(Nat) { size(_) => 1 }
            satisfy (@A: Type, @B: Type, use Size(A), use Size(B)) -> Size(Pair(A, B)) {
                size(p) => Size/size(p.x) + Size/size(p.y)
            }
            let sized(@A: Type, use Size(A), a: A) -> Nat => Size/size(a);
            let go() -> Nat =>
                ${lines}
                sized(x${levels});
            print(Nat/to_str(go()))
            "#,
            lines = lines,
            levels = levels
        )
    };
    let calls = |levels| bound(&program(levels), |_, rhs| matches!(rhs, Rhs::Apply { .. }));

    assert_eq!([calls(2) - calls(1), calls(3) - calls(2)], [1, 1]);
    assert_eq!(run(&program(3)), b"8");
}

#[test]
fn two_values_written_apart_stay_two() {
    let source = over_shapes(
        r#"
        let beside(a: Shape, b: Shape) -> Nat => weigh(a) + weigh(b);
        print(Nat/to_str(beside(
            Shape/fork(Shape/tip(), Shape/tip()),
            Shape/fork(Shape/tip(), Shape/tip()))))
        "#,
    );

    assert_eq!(forks(&source), 2);
    assert_eq!(run(&source), b"4");
}

// The second arm needs the first's fork as well, which is bound in a block no run of the second enters.
#[test]
fn a_value_bound_in_an_arm_is_bound_again_in_the_next() {
    let source = over_shapes(
        r#"
        let go(n: Nat) -> Nat =>
            match n
            | 0 => weight(twice(seed))
            | _ => weight(twice(twice(seed)))
            end;
        print(Nat/to_str(go(0) * 10 + go(1)))
        "#,
    );

    assert_eq!(forks(&source), 3);
    assert_eq!(run(&source), b"24");
}

// The function names nothing around it, so it closes over nothing.
#[test]
fn a_value_bound_around_a_function_is_bound_again_in_its_body() {
    let source = over_shapes(
        r#"
        let go() -> Nat =>
            let outside = weight(twice(seed));
            let inside = (k: Nat) => weight(twice(seed)) + k;
            inside(outside);
        print(Nat/to_str(go()))
        "#,
    );

    assert_eq!(forks(&source), 2);
    assert_eq!(run(&source), b"4");
}
