use {
    super::*,
    crate::{test_support::*, *},
    curios_common::{Qualifier, fill},
    curios_module::Overlay,
    curios_pipeline::Judging,
    curios_surface::WrittenIn,
};

/// `text` as a loose subject, the way the one-shot transport admits one from standard input: a program, or a module of its own.
fn loose(text: &str) -> Subject {
    stdin_subject(text, WrittenIn::Program)
}

/// What the program `text` holds of the declaration at `path`, asked the way the one-shot transport asks.
fn rows_of(text: &str, path: &str) -> Option<Vec<Row>> {
    footprint(
        &Judging::default(),
        loose(text),
        &Global::Authored(Qualifier::from([path])),
        &Overlay::default(),
        None,
        &mut |_| {},
    )
    .expect("the program compiles")
    .map(|(_, rows)| rows)
}

#[test]
fn a_module_has_no_footprint() {
    let refused = footprint(
        &Judging::default(),
        loose("let helper(x : /std/Nat) -> /std/Nat => x + 1;\n"),
        &Global::Authored(Qualifier::from(["helper"])),
        &Overlay::default(),
        None,
        &mut |_| {},
    );

    assert!(matches!(refused, Err(Unfooted::Unit)), "{refused:?}");
}

/// A declaration nothing the program runs reaches is not linked, in one row labelled by its path: the program holds none of its functions to tell apart.
#[test]
fn a_declaration_the_program_never_reaches_is_not_linked() {
    let rows = rows_of(
        "let helper(x : /std/Nat) -> /std/Nat => x + 1;\n/std/print(\"hello\\n\")",
        "helper",
    );

    assert_eq!(
        rows,
        Some(vec![Row {
            label: Some("/helper".to_string()),
            fate: Fate::NotLinked,
            bytes: None,
            rebuilds: None,
            refused: None,
        }])
    );
}

#[test]
fn a_path_naming_nothing_in_scope_has_no_footprint() {
    assert_eq!(rows_of("/std/print(\"hello\\n\")", "absent"), None);
}

/// A program reading `n` from its arguments, so nothing folds away: `count` a tail recursion adding `sum_squares` of each number below `n`, `sum_squares` folding `square` over a range, and `fib` a recursion of two calls, which no pass makes a loop of.
const RECURSIONS: &str = "use /std/{Str, Nat, List, Option, Result, Io, Proc, Fmt}
use /std/Io/{Try}

let square(n: Nat) -> Nat => n * n;

let sum_squares(n: Nat) -> Nat => List/fold(List/range(0, n), 0, (k, acc) => acc + square(k));

let count(k: Nat, acc: Nat) -> Nat =>
    match k | 0 => acc | p + 1 => count(p, acc + sum_squares(p)) end;

let fib(n: Nat) -> Nat =>
    match n | 0 => 0 | p + 1 => match p | 0 => 1 | q + 1 => fib(p) + fib(q) end end;

let execute() -> Try(Str, {}) =>
    let arguments = Proc/args()!;
    let bytes = Option/to_result(List/first(arguments), \"no input\")!;
    let s = Result/map_failure(Str/try_of_bytes(bytes), (_) => \"invalid utf-8\")!;
    let n = Option/to_result(Nat/try_of_str(Str/trim(s)), \"bad input\")!;
    let () = Fmt/print(\"%\\n\")(count(n, 0))!;
    let () = Fmt/print(\"%\\n\")(fib(n))!;
    Try/pure(());

execute()
";

/// A recursion that keeps its frames is kept, weighed by its body, and the heap twin the frame bound made of it stands under it, weighed with what it lifted out of itself for its frames to wait in.
#[test]
fn a_recursion_kept_is_weighed_with_its_heap_twin_under_it() {
    let rows = rows_of(RECURSIONS, "fib").expect("`/fib` is declared");

    let [kept, twin] = rows.as_slice() else {
        panic!("{rows:?}");
    };
    assert_eq!(kept.label.as_deref(), Some("/fib"));
    assert_eq!(kept.fate, Fate::Kept);
    assert!(kept.bytes.is_some_and(|bytes| bytes > 0), "{rows:?}");
    assert_eq!(twin.fate, Fate::HeapTwin);
    assert!(twin.bytes.is_some_and(|bytes| bytes > 0), "{rows:?}");
}

/// A tail recursion contified into its caller is no function of its own: the loop it became stands in the caller, which the row names.
#[test]
fn a_loop_contified_into_its_caller_is_inlined_into_it() {
    let rows = rows_of(RECURSIONS, "count").expect("`/count` is declared");

    let [
        Row {
            fate: Fate::InlinedInto(callers),
            bytes: None,
            ..
        },
    ] = rows.as_slice()
    else {
        panic!("{rows:?}");
    };
    assert!(!callers.is_empty());
}

/// A function inlined whole as straight-line code leaves nothing of its own, and costs nothing of its own.
#[test]
fn a_function_inlined_whole_is_absorbed() {
    let rows = rows_of(RECURSIONS, "square").expect("`/square` is declared");

    assert_eq!(
        rows,
        [Row {
            label: Some("/square".to_string()),
            fate: Fate::Absorbed,
            bytes: None,
            rebuilds: None,
            refused: None,
        }]
    );
}

/// A program that finishes with the right child of a tree and builds a leaf beside it: `probe`, called twice and so kept, then sums `again`, the whole tree or its left child alone.
fn leaf_beside_a_child(again: &str) -> String {
    fill!(
        "use /std/{Str, Nat, List, Option, Result, Io, Proc, Fmt}
use /std/Io/{Try}

induct Tree: Type
| leaf(Nat, Nat)
| node(Nat, Tree, Nat, Tree)
end

let build(d: Nat, v: Nat) -> Tree =>
    match d
    | 0 => Tree/leaf(v, v)
    | e + 1 => Tree/node(v, build(e, v * 2), v, build(e, v * 2 + 1))
    end;

let sum(t: Tree) -> Nat =>
    match t | leaf(a, b) => a + b | node(a, l, b, r) => a + sum(l) + b + sum(r) end;

let pick(@T: Type, n: Nat, a: T, b: T) -> T =>
    match n | 0 => a | m + 1 => pick(m, b, a) end;

let probe(n: Nat) -> Nat =>
    let u = build(n, 1);
    match u
    | leaf(_, _) => 0
    | node(_, l, _, r) =>
        match r
        | leaf(_, _) => 0
        | node(k, _, _, _) =>
            let fresh = pick(n, Tree/leaf(n, k), Tree/leaf(k, n));
            sum(${again}) * 1000 + sum(fresh)
        end
    end;

let execute() -> Try(Str, {}) =>
    let arguments = Proc/args()!;
    let bytes = Option/to_result(List/first(arguments), \"no input\")!;
    let s = Result/map_failure(Str/try_of_bytes(bytes), (_) => \"invalid utf-8\")!;
    let n = Option/to_result(Nat/try_of_str(Str/trim(s)), \"bad input\")!;
    let () = Fmt/print(\"%\\n\")(probe(n) + probe(n + 1))!;
    Try/pure(());

execute()
",
        again
    )
}

/// A construction beside a value it could have been written into, which something read afterwards still holds, is counted beside the rebuilds and says what refused it; where nothing reads the holder again, it is a rebuild and nothing was refused.
#[test]
fn a_write_the_holder_of_its_value_refuses_is_counted_and_says_so() {
    for (again, rebuilds, refused) in [("u", 0, 1), ("l", 1, 0)] {
        let rows = rows_of(&leaf_beside_a_child(again), "probe").expect("`/probe` is declared");

        let [row] = rows.as_slice() else {
            panic!("{rows:?}");
        };
        assert_eq!(row.fate, Fate::Kept);
        assert_eq!(row.rebuilds, Some(rebuilds), "{rows:?}");
        let writes = row.refused.as_ref().expect("a kept function has a body");
        assert_eq!(writes.len(), refused, "{rows:?}");
        for (function, write) in writes {
            assert_eq!(function.as_deref(), Some("/probe"));
            assert!(write.into.ends_with("$r"), "{write:?}");
            assert!(
                write.because.contains("$u still holds ")
                    && write.because.ends_with("$r, and is read after"),
                "{write:?}"
            );
        }
    }
}
