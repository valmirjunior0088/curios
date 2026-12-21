//! Goals, `!`, a match as the matrix it is written as, its guards, and the packed runs constant atoms fold into.

use {
    crate::into_core::test_support::*,
    curios_core::Build,
    curios_surface::{HoleKey, Lowered, LoweredGuard, LoweredPattern, Node, Transient},
};

#[test]
fn a_goal_lowers_to_a_goal_under_a_key_of_its_own() {
    // A written `?` is keyed as a desugared hole is, and stays a goal, which elaboration opens to a metavariable zonk reports.
    assert_eq!(run("?"), Lowered::lowered_goal(HoleKey(0)));
}

#[test]
fn distinct_goals_get_distinct_keys() {
    // Two goals in one declaration draw distinct keys, in the order they are written, from the counter its holes share.
    let term = run("(?, ?)");
    assert_eq!(
        term,
        Lowered::tuple([
            Lowered::lowered_goal(HoleKey(0)),
            Lowered::lowered_goal(HoleKey(1)),
        ]),
    );
}

#[test]
fn bang_lowers_to_the_bang_transient() {
    // A written function body is a region root: `x!` hoists to it as a `Bang` transient holding the action and the continuation over a gensym'd binder. `elaborate_bang` later replaces the node with the `/std/ops/Monad/bind` application, inserting the witness slot and implicits during core elaboration.
    let expected = Lowered::bang(
        // `x` resolves to nothing, so it lowers to a binder identity that core will report as unbound — never to a global that a same-named root-level definition could satisfy.
        Lowered::var(curios_core::Var::free(curios_core::Free::local(
            0,
            Some("x"),
        ))),
        Lowered::func(
            [(
                curios_core::Free::local(1, None),
                Lowered::lowered_hole(HoleKey(0)),
            )],
            Lowered::var(curios_core::Var::free(curios_core::Free::local(1, None))),
        ),
    );
    let function = run("() => x!");
    let Node::Core(curios_core::Subterm::Func(function)) = &*function else {
        panic!("expected a function");
    };
    assert_eq!(*function.telescope.terminal(), expected);
}

#[test]
fn a_bind_guard_that_cannot_fail_is_rejected() {
    // `| let x = n =>` binds irrefutably — its arm takes every value, so the arms after it are dead. Refused: an unconditional binding is a `let` of the arm's body.
    let error = run_err("match | let x = n => x | _ => 0 end");
    assert!(
        error.contains("irrefutable pattern")
            && error.contains("bind it in the arm's body, after `=>`"),
        "unexpected error: {error}"
    );
}

#[test]
fn a_named_final_arm_lowers_as_a_row_binding_its_name() {
    // A named final arm after arms that dispatch lowers as the `_` there does, a row that takes nothing apart, binding its name: whether the name is a constructor of what the arms take apart is elaboration's to say, which reads the scrutinee's family.
    let term = run("match m | some(x) => x | rest => 0 end");

    let Node::Transient(Transient::Matrix(matrix)) = &*term else {
        panic!("expected a matrix at the top, got {term:?}");
    };
    let last = matrix.rows().last().expect("the match has rows");
    assert!(matches!(last.pattern(), LoweredPattern::Binder));
    assert_eq!(last.pattern().binders(), 1);
}

#[test]
fn a_match_lowers_to_the_matrix_it_is_written_as() {
    // A match is handed on as its arms, each a pattern and its body as a scope over the names the pattern binds, in the order it writes them, a `_` binding none: elaboration compiles the patterns, where the scrutinee's type is known. A binder beside a concrete pattern is nothing lowering refuses. (The names are unbound: each lowers to a binder elaboration would report.)
    let term = run("match m | some(some(x)) => x | some(_) => 0 | none() => 1 end");

    let Node::Transient(Transient::Matrix(matrix)) = &*term else {
        panic!("expected a matrix at the top, got {term:?}");
    };
    assert_eq!(
        matrix
            .rows()
            .map(|row| row.pattern().binders())
            .collect::<Vec<_>>(),
        [1, 0, 0],
    );
    for row in matrix.rows() {
        assert_eq!(row.body().arity(), row.pattern().binders());
    }
}

#[test]
fn constant_atoms_fold_into_the_packed_run() {
    // A constant atom folds into the neighbouring run whatever radix spells it, so the literal stays one `Intrinsic::Bytes` rather than an append onto one. Conversion equates the spellings either way — `curios_core`'s `peel_sequence` reads a concrete appended atom as the generator it is — so this pins the compaction, not the meaning. (The names are unbound: each lowers to a binder elaboration would report.)
    assert_eq!(run(r"0x[0x48, 0x69]"), run(r"0x[72, 105]"));
    assert!(!format!("{:?}", run(r"0x[0x48, 0x69]")).contains("BytesAppend"));

    // A symbolic atom cannot fold, and keeps the append the fold exists to avoid.
    assert!(format!("{:?}", run(r"0x[0x48, b]")).contains("BytesAppend"));

    // Past `Byte` range, or carrying a written sign, an entry stays an atom: elaboration reports it against the expected element type instead of the fold silently truncating it.
    assert!(format!("{:?}", run(r"0x[300]")).contains("BytesAppend"));
    assert!(format!("{:?}", run(r"0x[+1]")).contains("BytesAppend"));
}

#[test]
fn a_literal_reads_right_nested_and_appends_only_its_last_element() {
    // A concatenation computes on its first operand, so a literal is the operands it writes in a row, `acc ++ ([x] ++ xs)`: a run between two spreads is an operand of its own, whatever it holds, and a single element ends a literal as an append onto the spread before it. Written as an append in the middle, `[..acc, x, ..xs]` would be `(acc ++ [x]) ++ xs`, which conversion does not regroup. (The names are unbound: each lowers to a binder elaboration would report.)
    assert_eq!(run("[..acc, x, ..xs]"), run("[..acc, ..[x], ..xs]"));
    assert!(format!("{:?}", run("[..acc, x]")).contains("ListAppend"));
    assert!(!format!("{:?}", run("[..acc, x, ..xs]")).contains("ListAppend"));

    assert_eq!(run(r"0x[..acc, b, ..bs]"), run(r"0x[..acc, ..0x[b], ..bs]"));
    assert!(format!("{:?}", run(r"0x[..acc, b]")).contains("BytesAppend"));
    assert_eq!(run(r"0x[..acc, b, c]"), run(r"0x[..acc, ..0x[b, c]]"));
}

#[test]
fn a_lone_non_sequence_spread_keeps_its_concat_wrapper() {
    // `[..true]` must not collapse to the bare operand, which would lower the literal to `true` and typecheck it as `Bool`, never having been a list at all. Only the family the literal itself builds may collapse; anything else keeps its `ListConcat`/`BytesConcat` wrapper so elaboration checks the spread against the sequence type. (The names are unbound: each lowers to a binder elaboration would report.)
    assert!(format!("{:?}", run("[..true]")).contains("ListConcat"));
    assert!(format!("{:?}", run(r"0x[..true]")).contains("BytesConcat"));

    // A lone sequence-shaped spread still collapses to the value it already is.
    assert_eq!(run("[..[1, 2]]"), run("[1, 2]"));
    assert!(!format!("{:?}", run(r"0x[..0x[0x48]]")).contains("BytesConcat"));
}

/// A bind guard that takes nothing apart is refused at the binder it binds, the part of the arm the refusal is about.
#[test]
fn a_match_refusal_stands_at_the_binder_it_is_about() {
    let (source, underlined) = (
        "match | let some(x) = m => x | let y = m => 0 | _ => 1 end",
        "y",
    );
    let report = run_err_report(source);
    // The caret line under the source's one line: blanks to where the part begins, then a caret for each of its characters.
    let at = source.find(underlined).expect("the part is written");
    let carets = format!("│ {}{}", " ".repeat(at), "^".repeat(underlined.len()));
    assert!(
        report.lines().any(|line| line.ends_with(&carets)),
        "{source}\n{report}"
    );
}

#[test]
fn an_arm_lowers_to_a_row_for_each_alternative() {
    // Each alternative is a row of its own arm, the body lowered again under the names it binds, so each is typed apart: `x` alone, the `_` beside it binding nothing.
    let term = run("match m | left(x, _) | right(_, x) => x | none() => 0 end");

    let Node::Transient(Transient::Matrix(matrix)) = &*term else {
        panic!("expected a matrix at the top, got {term:?}");
    };
    assert_eq!(
        matrix
            .arms
            .iter()
            .map(|arm| arm.alternatives.len())
            .collect::<Vec<_>>(),
        [2, 1]
    );
    let binders = matrix.arms[0]
        .alternatives
        .iter()
        .map(|row| {
            assert_eq!(row.body().arity(), row.pattern().binders());
            row.body().arity()
        })
        .collect::<Vec<_>>();
    assert_eq!(binders, [1, 1]);
}

#[test]
fn alternatives_that_bind_different_names_are_refused() {
    // The body reads each name the arm binds in every alternative, and one an alternative lacks would read whatever else it names there.
    let error = run_err("match m | some(x) | none() => x | _ => 0 end");
    assert!(
        error.contains("`x` is bound by another alternative of this arm and not by this one"),
        "unexpected error: {error}"
    );
}

#[test]
fn a_guard_lowers_to_a_scope_over_the_names_written_before_it() {
    // Each guard is a scope over the names the pattern and the guards before it bind, and the body one over all of them: a bind guard adds its pattern's names for what follows it.
    let term = run("match m | some(x), x > 1, let some(y) = f(x), y > x => y | _ => 0 end");

    let Node::Transient(Transient::Matrix(matrix)) = &*term else {
        panic!("expected a matrix at the top, got {term:?}");
    };
    let row = &matrix.arms[0].alternatives[0];
    assert_eq!(
        row.guards()
            .iter()
            .map(|guard| guard.scope().arity())
            .collect::<Vec<_>>(),
        [1, 1, 2],
    );
    assert!(matches!(row.guards()[1], LoweredGuard::Binds { .. }));
    assert_eq!(row.binders(), 2);
}

#[test]
fn a_match_with_no_head_lowers_to_a_matrix_over_the_unit_value() {
    // A match with no head is the match of no columns: its head is `()`, and every row writes `_`, a wildcard, which binds nothing, its guards being all it tests.
    let term = run("match | p => a | let some(x) = o => x | _ => 0 end");

    let Node::Transient(Transient::Matrix(matrix)) = &*term else {
        panic!("expected a matrix at the top, got {term:?}");
    };
    assert_eq!(matrix.head, Lowered::tuple(Vec::<Lowered>::new()));
    assert!(
        matrix
            .rows()
            .all(|row| matches!(row.pattern(), LoweredPattern::Wildcard(_)))
    );
    assert_eq!(
        matrix
            .rows()
            .map(|row| row.guards().len())
            .collect::<Vec<_>>(),
        [1, 1, 0],
    );
}

/// A nesting is lowered however deep it goes, whichever way each level is entered: an arm and a function's body as regions of their own, an argument, an element, a slot and an action on the spine of the region they stand in. Deep enough that a level which takes no stack of its own overflows the segment a lowering begins on.
#[test]
fn a_deep_nesting_is_lowered_without_overflowing() {
    const DEEP: usize = 20_000;

    for (open, close) in [
        ("match x | 0 => 0 | _ => ", " end"),
        ("(y) => ", ""),
        ("f(", ")"),
        ("[", "]"),
        ("(0, ", ")"),
        ("f(", ")!"),
    ] {
        run(&format!("{}0{}", open.repeat(DEEP), close.repeat(DEEP)));
    }
}
