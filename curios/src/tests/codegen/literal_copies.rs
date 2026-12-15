//! A function copied for a literal keeps every arm of the function it copies, and an arm that reads the literal as another kind, which no run arrives at, ends there: the build goes on, and nothing in the copy is answered with what the literal holds.

use {crate::test_support::*, curios_anf::test_support::*, curios_common::fill};

/// `walk` over `At(b)`, an `Option(Nat)` at `true` and `${other}` at `false`, called with the literal `some(2)`: the copy made for the literal keeps the arms for `false`, which read it as `${other}`. No argument is given, so `n` is zero and the answer is the literal's payload.
fn walked(declarations: &str, other: &str, made: &str, read: &str) -> String {
    fill!(
        r#"
        use /std/{Bool, List, Nat, Option, Proc}
        ${declarations}
        let At(b: Bool) -> Type => match b | true => Option(Nat) | false => ${other} end;
        let walk(n: Nat, b: Bool, x: At(b)) -> Nat =>
            match n
            | 0 => match b | true => match x | none() => 0 | some(k) => k end | false => ${read} end
            | m + 1 => match b
                | true => let k = match x | none() => 0 | some(k) => k end; walk(m, false, ${made})
                | false => walk(m, true, Option/some(${read}))
                end
            end;
        let entry() -> /std/Io({}) =>
            let args = Proc/args()!;
            /std/print(Nat/to_str(walk(List/length(args), true, Option/some(2))));
        entry()
        "#,
        declarations,
        other,
        made,
        read
    )
}

#[test]
fn an_arm_reading_the_literal_as_another_kind_is_ended() {
    for (declarations, other, made, read) in [
        ("", "{Nat, Nat}", "(k, 1)", "x.0 + x.1"),
        (
            "struct R: Type { a: Nat, c: Nat }",
            "R",
            "R{ a = k, c = 1 }",
            "x.a + x.c",
        ),
        (
            "induct Two: Type | one(n: Nat) | two(n: Nat) end",
            "Two",
            "Two/one(k)",
            "match x | one(j) => j | two(j) => j + 1 end",
        ),
    ] {
        assert_eq!(
            run(&walked(declarations, other, made, read)),
            b"2",
            "{other}"
        );
    }
}

/// The type an arm reads `x` at is a variable the arm's constructor solves, so inside the arm it reads as the pair it was solved to.
#[test]
fn an_arm_whose_type_variable_another_constructor_solves_is_ended() {
    let source = r#"
        use /std/{List, Nat, Option, Proc}
        induct Ty: (Type) -> Type | pair(): ({Nat, Nat}) | opt(): (Option(Nat)) end
        let walk(n: Nat, @A: Type, x: A, t: Ty(A)) -> Nat =>
            match n
            | 0 => match t | pair() => x.0 + x.1 | opt() => match x | none() => 0 | some(k) => k end end
            | m + 1 => match t
                | pair() => walk(m, Option/some(x.0 + x.1), Ty/opt())
                | opt() => walk(m, match x | none() => (0, 0) | some(k) => (k, k) end, Ty/pair())
                end
            end;
        let entry() -> /std/Io({}) =>
            let args = Proc/args()!;
            /std/print(Nat/to_str(walk(List/length(args), Option/some(2), Ty/opt())));
        entry()
    "#;

    assert_eq!(run(source), b"2");
}

#[test]
fn a_tuple_inside_the_literal_matched_as_a_variant_ends_its_arm() {
    let source = r#"
        use /std/{Bool, List, Nat, Option, Proc}
        let At(b: Bool) -> Type => match b | true => {Nat, Nat} | false => Option(Nat) end;
        let walk(n: Nat, b: Bool, x: Option(At(b))) -> Nat =>
            match x
            | none() => 0
            | some(y) => match n
                | 0 => match b | true => y.0 + y.1 | false => match y | none() => 0 | some(k) => k end end
                | m + 1 => match b
                    | true => walk(m, false, Option/some(Option/some(y.0 + y.1)))
                    | false => walk(m, true, Option/some(match y | none() => (0, 0) | some(k) => (k, k) end))
                    end
                end
            end;
        let entry() -> /std/Io({}) =>
            let args = Proc/args()!;
            /std/print(Nat/to_str(walk(List/length(args), true, Option/some((1, 2)))));
        entry()
    "#;

    assert_eq!(run(source), b"3");
}

/// `walk` reads `y`, a `P` in the literal, as the `R` its type is at `false`: a field by position would be `P`'s.
const ANOTHER_STRUCTURE: &str = r#"
    use /std/{Bool, List, Nat, Option, Proc}
    struct P: Type { p: Nat, q: Nat }
    struct R: Type { a: Nat, c: Nat }
    let At(b: Bool) -> Type => match b | true => P | false => R end;
    let walk(n: Nat, b: Bool, x: Option(At(b))) -> Nat =>
        match n
        | 0 => 0
        | m + 1 => match x
            | none() => 0
            | some(y) => match b
                | true => walk(m, false, Option/some(R{ a = y.p, c = y.q }))
                | false => walk(m, true, Option/some(P{ p = y.a + y.c, q = 3 }))
                end
            end
        end;
    let entry() -> /std/Io({}) =>
        let args = Proc/args()!;
        /std/print(Nat/to_str(walk(List/length(args), true, Option/some(P{ p = 2, q = 5 }))));
    entry()
"#;

/// `walk` matches the literal `some(2)` as the `Two` its type is at `false`, with a default arm: the default would answer for a constructor of another family.
const ANOTHER_FAMILY: &str = r#"
    use /std/{Bool, List, Nat, Option, Proc}
    induct Two: Type | one(n: Nat) | two(n: Nat) end
    let At(b: Bool) -> Type => match b | true => Option(Nat) | false => Two end;
    let walk(n: Nat, b: Bool, x: At(b)) -> Nat =>
        match n
        | 0 => 0
        | m + 1 => match b
            | true => walk(m, false, Two/one(match x | none() => 0 | some(k) => k end))
            | false => walk(m, true, Option/some(match x | one(k) => k | _ => 7 end))
            end
        end;
    let entry() -> /std/Io({}) =>
        let args = Proc/args()!;
        /std/print(Nat/to_str(walk(List/length(args), true, Option/some(2))));
    entry()
"#;

/// Each function `digest` holds under `name`, as the count of its parameters and the lines of its body, which [`shape`] nests under the function's own line.
fn functions_named<'a>(digest: &'a str, name: &str) -> Vec<(usize, Vec<&'a str>)> {
    let lines: Vec<&str> = digest.lines().collect();
    let depth = |line: &str| line.len() - line.trim_start().len();
    lines
        .iter()
        .enumerate()
        .filter_map(|(at, &line)| {
            let (spelled, params) = line
                .trim_start()
                .strip_prefix("function ")?
                .split_once('(')?;
            if !spelled.ends_with(&format!("${name}")) {
                return None;
            }
            let count = match params.strip_suffix(')')? {
                "" => 0,
                params => params.split(", ").count(),
            };
            let body = lines[at + 1..]
                .iter()
                .take_while(|&&below| depth(below) > depth(line))
                .copied()
                .collect();
            Some((count, body))
        })
        .collect()
}

#[test]
fn no_copy_answers_a_read_with_another_structures_field_or_another_familys_default() {
    for source in [ANOTHER_STRUCTURE, ANOTHER_FAMILY] {
        let digest = shape(&anf_optm(source));
        let walks = functions_named(&digest, "/walk");
        let Some(widest) = walks.iter().map(|&(params, _)| params).max() else {
            panic!("the program holds walk:\n{digest}");
        };
        let copies: Vec<&Vec<&str>> = walks
            .iter()
            .filter(|&&(params, _)| params < widest)
            .map(|(_, body)| body)
            .collect();
        assert!(
            !copies.is_empty(),
            "walk is copied for its literal:\n{digest}"
        );
        assert!(
            copies
                .iter()
                .all(|body| body.iter().any(|line| line.trim() == "Unreachable")),
            "each copy ends the arm that reads its literal as another kind:\n{digest}"
        );
    }
}
