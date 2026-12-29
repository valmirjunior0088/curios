//! Sequencing lowers at every lexical depth, with each region's monad left to elaboration.

use crate::into_core::test_support::*;

#[test]
fn bangs_lower_in_value_regions_at_every_lexical_depth() {
    for source in [
        "action!",
        "def x: M = action!; x",
        "let x = action!; x",
        "match flag | true => action! | false => fallback end",
        "match | flag => action! | _ => fallback end",
        "def x: C = C { field = action! }; x",
        "test t => action!; tail",
        "concept C(A: Type): pub Type { field: M } satisfy (@A: Type) -> C(A) { field = action! } tail",
    ] {
        let _ = run(source);
    }
}

#[test]
fn function_bodies_keep_their_sequencing_regions() {
    for source in [
        "() => action!",
        "def f() -> M => action!; f()",
        "def f: () -> M = () => action!; f()",
        "def f() -> M => let x: A = action!; finish(x); f()",
        "def f() -> M => let x = action!; finish(x); f()",
        "def f() -> M => let g() -> N => action!; finish(g()); f()",
        "def c: C = C { field() => action! }; c",
        "(field() => action!,)",
        "concept C(A: Type): pub Type { field() -> M } satisfy (@A: Type) -> C(A) { field() => action! } tail",
    ] {
        let _ = run(source);
    }
}

#[test]
fn sibling_values_lower_their_own_sequencing_regions() {
    let _ = run("def f() -> M => first!;\nsecond!");
}

#[test]
fn functions_inside_type_expressions_use_the_same_sequencing_lowering() {
    for source in [
        "def x: action! = body; x",
        "def x: (() => let chosen: M = action!; project(chosen))() = body; x",
        "def x: (() => let f() -> M => action!; project(f()))() = body; x",
        "def x: (() => let f: () -> M = () => action!; project(f()))() = body; x",
        "def x: F(() => action!) = body; x",
    ] {
        let _ = run(source);
    }
}

/// A guard decides which arm is taken and holds no action: a `!` in one, under a match with a head or with none, is refused in those words with the explicit form shown, while one inside a lambda the guard writes belongs to that lambda's body.
#[test]
fn a_guards_action_is_refused_naming_the_explicit_form() {
    for source in [
        "match | flag! => yes | _ => no end",
        "match o | some(x), check(x)! => yes | _ => no end",
    ] {
        let refused = run_err_report(source);
        assert!(
            refused.contains("action in a guard") && refused.contains("let held = action!"),
            "{source}: {refused}"
        );
    }
    let _ = run("match | all((x) => check(x)!) => yes | _ => no end");
}

/// What stands after `&&` or `||` is read only where what stands before it leaves the answer open, so it holds no action: a `!` there is refused by the operator, with the form that performs the action always and the one that performs it there alone. One before the operator, one after another operator and one inside a lambda stand.
#[test]
fn an_action_after_a_connective_is_refused_naming_both_forms() {
    for (source, told) in [
        (
            "() => yes && check!",
            [
                "action after `&&`",
                "`| true => let held = action!; …` and `| false => Monad/pure(false)`",
            ],
        ),
        (
            "() => yes || check!",
            [
                "action after `||`",
                "`| true => Monad/pure(true)` and `| false => let held = action!; …`",
            ],
        ),
        (
            "() => yes && (no || check!)",
            ["action after `||`", "let held = action!;"],
        ),
        (
            "() => yes && one + check!",
            ["action after `&&`", "bind it ahead: `let held = action!;`"],
        ),
        (
            "() => ready && size()! > 3",
            [
                "`| true => let held = action!; …` and `| false => Monad/pure(false)`",
                "bind it ahead: `let held = action!;`",
            ],
        ),
        (
            "() => one && check!",
            [
                "the right side of `&&` holds no `!`",
                "at `Bool` it runs only where its left side is `true`",
            ],
        ),
    ] {
        let refused = run_err_report(source);
        assert!(
            told.iter().all(|said| refused.contains(said)),
            "{source}: {refused}"
        );
    }
    for source in [
        "() => check! && yes",
        "() => one + check!",
        "() => yes && all((x) => check(x)!)",
    ] {
        let _ = run(source);
    }
}
