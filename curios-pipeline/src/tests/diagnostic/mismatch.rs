//! How a mismatch and a goal are spelled: universe instances withheld, implicit parameters marked, the place a refusal points at, and a name offered for one unbound.

use {crate::tests::test_support::*, curios_common::fill};

#[test]
fn a_proposition_where_a_proof_belongs_is_named_and_its_metavariables_are_not_numbered() {
    // The beginner's collision: the statement `Eq()(n + n, n * 2)` handed to `Eq/cong` where the proof `ih` belonged. The mismatch is `Prop` against an `Eq` whose indices never solved; the report says so in a sentence, and spells the unsolved indices `?` rather than as elaboration counters.
    let source = r#"
        use /std/{Nat, Eq, Io}

        def step(n: Nat, ih: Eq()(n + n, n * 2)) -> Eq()((n + 1) + (n + 1), (n + 1) * 2) =>
            Eq/cong((x) => x + 2, Eq()(n + n, n * 2));

        Io/pure(())
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();
    assert!(
        error.contains("inferred: `Prop`") && error.contains("expected: `Eq(@?)(?, ?)`"),
        "unexpected report: {error}"
    );
    assert!(
        error.contains("a proposition was given where a proof of it was expected"),
        "unexpected report: {error}"
    );
}

#[test]
fn a_type_given_where_something_of_it_belongs_is_told_so() {
    // The same collision with nothing left open: `True` where its own proof belongs, and `Nat` where a number does. What was given is the very type expected of it.
    for (binding, told) in [
        (
            "def _m: True = True;",
            "a proposition was given where a proof of it was expected",
        ),
        (
            "def _z: Nat = Nat;",
            "a type was given where a value of it was expected",
        ),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Io}
            use /std/Bool/{True}

            ${binding}

            Io/pure(())
            "#,
            binding,
        );
        let error = compile(&source).map(|_| ()).unwrap_err();
        assert!(
            error.contains("type mismatch") && error.contains(told),
            "unexpected report of `{binding}`: {error}"
        );
    }
}

/// The value a match is on, given in an arm at the type it was declared at, is refused at its case's, and told of the `let` that keeps the declared one, wherever the arm stands inside. Nothing is told of it where another type is the one expected, nor of a name such a `let` gave it.
#[test]
fn a_matched_value_wanted_at_its_declared_type_is_told_how_to_keep_it() {
    let told = "this arm gives `v` the type of its case\n│  to keep the declared one, above the `match`: `let whole = v;`";
    let report = |body: &str| {
        let source = fill!(
            r#"
            use /std/{Nat, List, Io}

            induct Vect: (Nat) -> pub Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end

            def f(xs: List(Nat), v: Vect(List/length(xs))) -> Vect(List/length(xs)) =>
                ${body};

            Io/pure(())
            "#,
            body,
        );
        compile(&source).map(|_| ()).err()
    };

    for body in [
        "match v | nil() => v | cons(_, _) => v end",
        "match v | nil() => v | cons(k, _) => match k | 0 => v | _ + 1 => v end end",
    ] {
        let refused = report(body).expect("an arm gives the value its case's type");
        assert!(
            refused.contains("type mismatch") && refused.contains(told),
            "{body}: {refused}"
        );
    }
    let kept = "let whole = v; match v | nil() => whole | cons(_, _) => whole end";
    assert_eq!(report(kept), None);
    for body in [
        "match v | nil() => let _: Vect(List/length(xs) + 1) = v; v | cons(_, _) => v end",
        "let whole = v; match v | nil() => let _: Vect(List/length(xs) + 1) = whole; whole | cons(_, _) => whole end",
    ] {
        let refused = report(body).expect("no value here is of a longer length");
        let first = refused
            .split("\n\n")
            .next()
            .expect("a report has a first paragraph");
        assert!(
            first.contains("type mismatch") && !first.contains("let whole = v;`"),
            "{body}: {refused}"
        );
    }
}

/// An action where what it answers belongs is told of the `!` that runs it, an `Io` and a structure over one alike, and a string literal where a character belongs of the quotes a character takes. An action that answers something else and a string that is no literal are told by their two sides alone.
#[test]
fn an_action_or_a_string_given_for_what_it_holds_is_told_what_to_write() {
    let refused = |binding: &str| {
        let source = fill!(
            r#"
            use /std/{Nat, Char, Str, Option, Io}

            ${binding}

            Io/pure(())
            "#,
            binding,
        );

        compile(&source).map(|_| ()).unwrap_err()
    };
    let action = "an action was given where its result was expected\n│  run it with `!`, inside another action";
    let quotes = "a string was given where a character was expected\n│  write a character between single quotes, `'a'`";
    let pure = "a value was given where an action with that result was expected\n│  make it one with `Io/pure`";

    for (binding, told) in [
        ("def _f(a: Io(Nat)) -> Nat => a;", action),
        ("def _f(a: Io/Try(Str, Nat)) -> Nat => a;", action),
        (r#"def _c: Char = "a";"#, quotes),
        ("def _f(n: Nat) -> Io(Nat) => n;", pure),
    ] {
        let error = refused(binding);
        assert!(
            error.contains("type mismatch") && error.contains(told),
            "unexpected report of `{binding}`: {error}"
        );
    }

    for binding in [
        "def _f(a: Io(Str)) -> Nat => a;",
        "def _f(s: Str) -> Io(Nat) => s;",
        "def _f(n: Nat) -> Io/Try(Str, Nat) => n;",
        "def _f(n: Nat) -> Option(Nat) => n;",
        "struct Job(A: Type): pub Type { run: Io(A) }\ndef _f(a: Job(Nat)) -> Nat => a;",
        "def _f(s: Str) -> Char => s;",
    ] {
        let error = refused(binding);
        assert!(
            error.contains("type mismatch")
                && !error.contains("run it with")
                && !error.contains(pure)
                && !error.contains(quotes),
            "unexpected report of `{binding}`: {error}"
        );
    }
}

/// A function given where what a call of it returns belongs is told of the call, written out where its caller writes no argument: a definition's, one whose parameters are all hidden, a method's, a parameter's, a field's, and one a `!` was put on. One that takes something is told so. Where a function belongs and another was given, and where the call would answer something else, the two types are told alone; and `Io/pure` is said of a function only where the `Io` due answers one.
#[test]
fn a_function_given_for_what_it_returns_is_told_to_be_called() {
    let refused = |item: &str| {
        let source = fill!(
            r#"
            use /std/{Nat, Str, Map, Proc, Io}

            concept Zero(A: Type): pub Type { zero() -> A }
            satisfy Zero(Nat) { zero() => 0 }
            struct Counter: pub Type { next: () -> Nat }
            def zero() -> Nat => 0;

            ${item}

            Io/pure(())
            "#,
            item,
        );

        compile(&source).map(|_| ()).unwrap_err()
    };
    let given = "a function was given where what it returns was expected";
    let pure = "make it one with `Io/pure`";

    for (item, call) in [
        ("def _n: Nat = zero;", "call it: `zero()`"),
        (
            "def _m: Map(Str, Nat) = Map/empty;",
            "call it: `Map/empty()`",
        ),
        ("def _n: Nat = Zero/zero;", "call it: `Zero/zero()`"),
        (
            "def _f(next: () -> Nat) -> Nat => next;",
            "call it: `next()`",
        ),
        (
            "def _f(c: Counter) -> Nat => c.next;",
            "call it: `c.next()`",
        ),
        (
            "def _f() -> Io({}) => let _a = Proc/args!; Io/pure(());",
            "call it: `Proc/args()`",
        ),
        ("def _s: Str = Nat/to_str;", "call it with what it takes"),
    ] {
        let error = refused(item);
        assert!(
            error.contains("type mismatch")
                && error.contains(&format!("{given}\n│  {call}"))
                && !error.contains(pure),
            "unexpected report of `{item}`: {error}"
        );
    }

    for (item, made) in [
        ("def _f: (Nat) -> Nat = zero;", false),
        ("def _s: Str = zero;", false),
        ("def _f() -> Io({}) => let _a = zero!; Io/pure(());", false),
        ("def _f(next: () -> Nat) -> Io(() -> Nat) => next;", true),
    ] {
        let error = refused(item);
        assert!(
            error.contains("type mismatch")
                && !error.contains(given)
                && error.contains(pure) == made,
            "unexpected report of `{item}`: {error}"
        );
    }
}

/// A value of a family is told of its one constructor that holds what was expected, at a parameter of the family, and of the `match` that takes it out: an `Option`'s, either of a `Result`'s, one of a program's own, an action held by one, and one whose parameter a numeral's default gives. Nothing is said where two constructors hold it or none does, where the part stands beside another or is of a type the declaration writes, where the parameter is open, and where a `match` may take nothing out: a list, a family that takes an index, and one whose constructors are not its reader's.
#[test]
fn a_value_one_constructor_holds_is_told_to_be_taken_out_with_a_match() {
    for (item, constructor) in [
        ("def _f(a: Option(Nat)) -> Nat => a;", Some("some")),
        ("def _f(a: Result(Str, Nat)) -> Nat => a;", Some("success")),
        ("def _f(a: Result(Str, Nat)) -> Str => a;", Some("failure")),
        ("def _f(a: Option(Io(Nat))) -> Io(Nat) => a;", Some("some")),
        ("def _n: Nat = Option/some(1);", Some("some")),
        (
            "induct Tree(A: Type): pub Type | leaf(A) | fork(Tree(A), Tree(A)) end\ndef _f(a: Tree(Nat)) -> Nat => a;",
            Some("leaf"),
        ),
        ("def _f(a: Result(Nat, Nat)) -> Nat => a;", None),
        ("def _f(a: Option(Str)) -> Nat => a;", None),
        ("def _n: Nat = Option/none();", None),
        ("def _f(a: List(Nat)) -> Nat => a;", None),
        ("def _f(a: Json) -> Str => a;", None),
        (
            "induct Twice(A: Type): pub Type | twice(A, A) end\ndef _f(a: Twice(Nat)) -> Nat => a;",
            None,
        ),
        (
            "induct Slot(A: Type): (Nat) -> pub Type | full(A): (1) | empty(): (0) end\ndef _f(a: Slot(Nat)(0)) -> Nat => a;",
            None,
        ),
        (
            "mod Own { pub induct Shut(A: Type): Type | shut(A) end }\ndef _f(a: Own/Shut(Nat)) -> Nat => a;",
            None,
        ),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Str, List, Option, Result, Json, Io}

            ${item}

            Io/pure(())
            "#,
            item,
        );
        let error = compile(&source).map(|_| ()).unwrap_err();
        let told = constructor.map(|constructor| {
            format!("its `{constructor}(_)` holds a value of the type expected\n│  take it out with a `match`")
        });
        assert!(
            error.contains("type mismatch")
                && told.as_ref().is_none_or(|told| error.contains(told))
                && error.contains("holds a value of the type expected") == told.is_some(),
            "unexpected report of `{item}`: {error}"
        );
    }
}

/// A pattern held to an action is told of the `!` that hands over its answer, as a mismatch is, whether it is of no fields, of a tuple, of a structure, of a constructor, of a number or of a list, over an `Io` and over a structure that wraps one and has a `Monad`. Held to a value that is no action, a structure over an `Io` with no `Monad` among them, it is told of its type alone.
#[test]
fn a_pattern_held_to_an_action_is_told_what_hands_over_its_answer() {
    let action = "an action was given where its result was expected\n│  run it with `!`, inside another action";

    for pattern in ["()", "(_, _)", "Point { x = _ }", "some(_)", "0", "[]"] {
        for (type_, told) in [
            ("Io(Nat)", true),
            ("Io/Try(Str, Nat)", true),
            ("Job(Nat)", false),
            ("Flt", false),
        ] {
            let source = fill!(
                r#"
                use /std/{Nat, Flt, Str, Io}

                struct Point: pub Type { x: Nat }
                struct Job(A: Type): pub Type { run: Io(A) }
                def _f(a: ${type_}) -> Nat => match a | ${pattern} => 0 end;

                Io/pure(())
                "#,
                type_,
                pattern,
            );
            let error = compile(&source).map(|_| ()).unwrap_err();
            assert!(
                error.contains(&format!("`{type_}`")) && error.contains(action) == told,
                "unexpected report of `{pattern}` at `{type_}`: {error}"
            );
        }
    }
}

/// A pattern held to a function is told of the call whose answer it takes apart, as a mismatch is, whether it is of no fields, of a tuple, of a structure, of a constructor, of a number, of a truth value, of a text or of a list; and of no call where the function answers something else.
#[test]
fn a_pattern_held_to_a_function_is_told_of_its_call() {
    let given = "a function was given where what it returns was expected";

    for (answer, pattern) in [
        ("{}", "()"),
        ("{Nat, Nat}", "(_, _)"),
        ("Point", "Point { x = _ }"),
        ("Option(Nat)", "some(_)"),
        ("Nat", "0"),
        ("Bool", "true"),
        ("Str", "\"a\""),
        ("List(Nat)", "[]"),
    ] {
        for (type_, call) in [
            (format!("() -> {answer}"), Some("call it: `a()`")),
            (
                format!("(Str) -> {answer}"),
                Some("call it with what it takes"),
            ),
            ("() -> Flt".to_string(), None),
        ] {
            let source = fill!(
                r#"
                use /std/{Nat, Bool, Flt, Str, List, Option, Io}

                struct Point: pub Type { x: Nat }
                def _f(a: ${type_}) -> Nat => match a | ${pattern} => 0 end;

                Io/pure(())
                "#,
                type_,
                pattern,
            );
            let error = compile(&source).map(|_| ()).unwrap_err();
            let told = call.map(|call| format!("{given}\n│  {call}"));
            assert!(
                told.as_ref().is_none_or(|told| error.contains(told))
                    && error.contains(given) == told.is_some(),
                "unexpected report of `{pattern}` at `{type_}`: {error}"
            );
        }
    }
}

/// A pattern held to a value one constructor of whose type holds what the pattern takes apart is told of that constructor, as a mismatch is, whether the pattern is of a tuple, of no fields, of a structure, of a number, of a text or of a list. Nothing is said where what is held is of another shape, and where two constructors hold it.
#[test]
fn a_pattern_held_to_what_a_constructor_holds_is_told_to_take_it_out() {
    for (type_, pattern, constructor) in [
        ("Option({Nat, Nat})", "(_, _)", Some("some")),
        ("Option({})", "()", Some("some")),
        ("Result(Str, Point)", "Point { x = _ }", Some("success")),
        ("Option(Nat)", "0", Some("some")),
        ("Option(Str)", "\"a\"", Some("some")),
        ("Option(List(Nat))", "[]", Some("some")),
        ("Option(Nat)", "(_, _)", None),
        ("Option({Nat, Nat})", "(_, _, _)", None),
        ("Option(Str)", "0", None),
        ("Result(Nat, Nat)", "0", None),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Str, List, Option, Result, Io}

            struct Point: pub Type { x: Nat }
            def _f(a: ${type_}) -> Nat => match a | ${pattern} => 0 end;

            Io/pure(())
            "#,
            type_,
            pattern,
        );
        let error = compile(&source).map(|_| ()).unwrap_err();
        let told = constructor.map(|constructor| {
            format!("its `{constructor}(_)` holds a value of the type expected\n│  take it out with a `match`")
        });
        assert!(
            error.contains(&format!("`{type_}`"))
                && told.as_ref().is_none_or(|told| error.contains(told))
                && error.contains("holds a value of the type expected") == told.is_some(),
            "unexpected report of `{pattern}` at `{type_}`: {error}"
        );
    }
}

#[test]
fn a_type_given_where_something_of_another_type_belongs_is_told_by_its_two_sides_alone() {
    // A proposition and a type where a number belongs: neither is `Nat`, so nothing of either was expected, and the report says no more than what was inferred and what was expected.
    for (binding, inferred) in [
        ("def _x: Nat = True;", "inferred: `Prop`"),
        ("def _y: Nat = Str;", "inferred: `Type`"),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Str, Io}
            use /std/Bool/{True}

            ${binding}

            Io/pure(())
            "#,
            binding,
        );
        let error = compile(&source).map(|_| ()).unwrap_err();
        assert!(
            error.contains(inferred) && error.contains("expected: `Nat`"),
            "unexpected report of `{binding}`: {error}"
        );
        assert!(
            !error.contains("was given where"),
            "unexpected report of `{binding}`: {error}"
        );
    }
}

#[test]
fn a_proof_handed_to_an_implicit_type_is_reported_as_a_proposition() {
    // `A` is declared at `Type` and the one candidate the argument offers it is the proposition `True`, which no `Type` admits: the implicit stays unsolved, and a mismatch against it would say `expected: ?`.
    let source = r#"
        use /std/{Io}
        use /std/Bool/{True}

        def keep(@A: Type, a: A) -> A => a;
        def proof: True = keep(True/qed());

        Io/pure(())
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();
    assert!(
        error.contains(
            "a proposition was given where the implicit argument `A` of `keep` takes a type"
        ) && error.contains("given: `True`"),
        "unexpected report: {error}"
    );
    assert!(
        !error.contains("expected: `?"),
        "unexpected report: {error}"
    );

    // A type handed to the same implicit is no such report.
    let source = r#"
        use /std/{Nat, Io}

        def keep(@A: Type, a: A) -> A => a;
        def data: Nat = keep(3);

        Io/pure(())
    "#;
    assert!(compile(source).is_ok());
}

#[test]
fn a_value_handed_to_an_implicit_proposition_is_reported_as_a_type() {
    // The mirror of the report above: `P` is declared at `Prop` and the one candidate the argument offers it is the type `Nat`, which no `Prop` admits.
    let source = r#"
        use /std/{Nat, Io}

        def proves(@P: Prop, p: P) -> Nat => 0;
        def count: Nat = proves(5);

        Io/pure(())
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();
    assert!(
        error.contains(
            "a type was given where the implicit argument `P` of `proves` takes a proposition"
        ) && error.contains("given: `Nat`"),
        "unexpected report: {error}"
    );
    assert!(
        !error.contains("expected: `?"),
        "unexpected report: {error}"
    );
}

#[test]
fn a_refusal_at_the_tail_of_a_let_is_placed_at_the_tail() {
    // A `let` block's tail is a term of its own: a mismatch at its root is reported where the tail is written, as one at a lambda's body is, and not under the block's first binding.
    let source = r#"
        use /std/{Nat, Bool, Io}

        def pick(x: Nat) -> Bool =>
            let n = 5;
            Nat/add(n, x);

        Io/pure(())
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();
    assert!(
        error.contains("Nat/add(n, x);") && !error.contains("let n = 5;"),
        "unexpected report: {error}"
    );
}

#[test]
fn an_unbound_name_is_offered_its_reachable_spelling_or_its_import() {
    // The transcript's two stalls, reported by the text stage, which is the one that can say what was meant: `cong` is a member of `Eq`, so the route through the imported `Eq` is offered, and no import; `Bool` is a root's child, so the import is the route. The prelude build elaborates every `/std` module through this same path, so a false report here would fail the workspace build before it reached this test.
    let source = r#"
        use /std/{Nat, Eq, Io}

        def step(n: Nat, ih: Eq()(n + n, n * 2)) -> Eq()((n + 1) + (n + 1), (n + 1) * 2) =>
            cong((x) => x + 2, ih);

        Io/pure(())
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();
    assert!(
        error.contains("`cong` is not in scope")
            && error.contains("did you mean `Eq/cong`?")
            && !error.contains("use /std/Eq"),
        "unexpected report: {error}"
    );

    let source = r#"
        use /std/{Io}

        def f(b: Bool) -> Bool => b;

        Io/pure(())
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();
    assert!(
        error.contains("`Bool` is not in scope")
            && error.contains("`Bool` is `/std/Bool`\n│  write it absolute, or `use /std/{Bool}`"),
        "unexpected report: {error}"
    );
    assert!(
        !error.contains("sys/Bool"),
        "a route this program may not write is not offered: {error}"
    );
    assert!(
        !error.contains("did you mean"),
        "a root's name is no module this program brought in: {error}"
    );
}

#[test]
fn a_rigid_mismatch_still_reports_as_a_mismatch() {
    let source = r#"
        use /std/{Nat, Io}

        def bad: Nat = true;

        Io/pure(())
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();
    assert!(
        error.contains("type mismatch"),
        "unexpected report: {error}"
    );
    assert!(
        !error.contains("undecided conversion"),
        "unexpected report: {error}"
    );
}

#[test]
fn goal_reports_spell_no_universe_instances() {
    // A goal under a match over a universe-polymorphic family must not report an instance such as `Eq.{?u311}(…)` — a spelling Curios does not even have. Report display erases universe instances, so no `.{` (and no `?u`) ever appears.
    let source = r#"
        use /std/{Nat, Eq}
        def double(n : Nat) -> Nat => n + n;
        def double_correct(n : Nat) -> Eq()(double(n), n * 2) =>
            match n
            | 0 => ?
            | p + 1 => ?
            end;
        def subject : /std/Nat = double(21);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert_eq!(
        error.matches("└─ [goal]").count(),
        2,
        "unexpected error: {error}"
    );
    assert!(!error.contains(".{"), "universe instance leaked: {error}");
    assert!(!error.contains("?u"), "universe meta leaked: {error}");
}

#[test]
fn mismatch_reports_spell_no_universe_instances() {
    // The goal path erases instances structurally; a mismatch carries raw terms to the formatter, which suppresses them at the printer. Same unspellable `.{…}`, same absence — over a nominal family, which is the only thing that carries an instance (`Bool` and `Nat` never did).
    let source = r#"
        use /std/{Nat, Str, Option}
        def bad : Str = Option/some(1);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("type mismatch"), "unexpected error: {error}");
    assert!(
        error.contains("inferred: `Option(Nat)`"),
        "unexpected error: {error}"
    );
    assert!(!error.contains(".{"), "universe instance leaked: {error}");
    assert!(!error.contains("?u"), "universe meta leaked: {error}");
}

#[test]
fn a_mismatch_over_a_polymorphic_head_spells_no_universe_metas() {
    // The instance suffixes are gone by the sibling above, but a `Type`'s *own* level is a separate node, and a diagnostic over a polymorphic head is where unsolved ones cluster: unsuppressed, this fixture would read `(A: Type.{?u263}) -> Nat` against `(#…: (#…: Type.{?u261}) -> Type.{?u262}) -> Nat`. Three placeholders, none of them the disagreement. A concrete level still prints — only a metavariable-headed one is suppressed, which `curios-core`'s `a_concrete_level_prints_where_a_metavariable_headed_one_is_suppressed` holds over terms built by hand: a declaration's levels are its callers', so a program's report meets none above zero that is decided.
    let source = r#"
        use /std/{Nat}
        def g(A : Type) -> Nat => 0;
        def f : ((Type) -> Type) -> Nat = g;
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("type mismatch"), "unexpected error: {error}");
    assert!(
        error.contains("(A: Type) -> Nat"),
        "unexpected error: {error}"
    );
    assert!(!error.contains("?u"), "universe meta leaked: {error}");
}

#[test]
fn a_mismatch_marks_an_implicit_nominal_parameter() {
    // `Eq(@A : Type) : (A, A) -> pub Prop` has one implicit parameter and two indices, so a use site writes `Eq()(5, 6)`. The type a mismatch shows is held as an `InductType`, which carries no plicities — leaving `Eq(Nat)(2 + 3, 2 + 3)`, an explicit argument where the surface takes an implicit one. The marks come from the type constructor's own definition, which is where lowering left them.
    let source = r#"
        use /std/{Nat, Eq}
        def claim : Eq()(2 + 3, 6) = Eq/refl();
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("inferred: `Eq(@Nat)(2 + 3, 2 + 3)`"),
        "implicit parameter not marked: {error}"
    );
    assert!(
        error.contains("expected: `Eq(@Nat)(2 + 3, 6)`"),
        "implicit parameter not marked: {error}"
    );
    assert!(error.contains("`5` and `6` differ"), "{error}");
}

/// The pair a comparison parted on is the deepest of values its reader writes whole. A text is one, given as a literal, computed by a call, or named: two built over variables are stated by the parts of them that differ, a name, a call or a literal, and by the calls that built them where no part is one. So is a value of a representation closed where the report is read, whose fields no reader there can name, and one given by a definition's name is stated as what the definition is. Two texts one past what is printed of each are stated from where they part. An open representation and a number are taken apart as before.
#[test]
fn a_pair_is_no_deeper_than_a_value_written_whole() {
    let told = "pub def told(n: Str) -> Str => Str/concat(n, \"bc\");";
    let long = format!(
        "pub def told(n: Str) -> Str => Str/concat(n, \"{}\");",
        "x".repeat(64)
    );
    let sealed = "pub mod m {
        use /std/{Nat}
        pub struct Sealed: Type { inner: Nat, twice: Nat }
        pub def make(n: Nat) -> Sealed => Sealed { inner = n + 1, twice = n + n };
        pub def more(v: Sealed, n: Nat) -> Sealed => Sealed { inner = v.inner + n, twice = v.twice + n };
    }";
    let open = "pub struct Open: pub Type { inner: Nat }";
    let double = "pub def double(n: Nat) -> Nat => n + n;";
    let name = "pub def name(s: Str, n: Nat) -> Str => Str/concat(s, Nat/to_str(n));";
    let named = "pub def one: Duration = Duration/of_secs(+1);
        pub def two: Duration = Duration/of_millis(+1500);
        pub def three: Duration = two;";
    let late = ["a", "b"].map(|last| format!("\"{}{last}\"", "x".repeat(64)));
    let late = late.join(", ");
    for (items, binders, sides, parted) in [
        ("", "", r#""abc", "b""#, r#"`"abc"` and `"b"` differ"#),
        ("", "", r#""ab", "ac""#, r#"`"ab"` and `"ac"` differ"#),
        ("", "c: Char, d: Char", "c, d", "`c` and `d` differ"),
        (
            "",
            "s: List(Nat), t: List(Nat)",
            "[1, ..s], [1, ..t]",
            "`s` and `t` differ",
        ),
        (
            told,
            "",
            r#"told("a"), "b""#,
            r#"`"abc"` and `"b"` differ, with `told` unfolded"#,
        ),
        (
            &*long,
            "",
            r#"told("a"), "b""#,
            r#"and `"b"` differ, with `told` unfolded"#,
        ),
        (
            "",
            "",
            r#"["ab", "c"], ["ab", "d"]"#,
            r#"`"c"` and `"d"` differ"#,
        ),
        ("", "", "'a', 'b'", "`'a'` and `'b'` differ"),
        (
            "",
            "",
            r#"Str/concat("ab", "c"), Str/concat("ab", "d")"#,
            r#"`"abc"` and `"abd"` differ, with `Str/concat` unfolded"#,
        ),
        ("", "s: Str", r#"s, "b""#, r#"`s` and `"b"` differ"#),
        ("", "s: Str", r#""b", s"#, r#"`"b"` and `s` differ"#),
        (
            open,
            "o: Open",
            "o, Open { inner = 1 }",
            "`o.inner` and `1` differ",
        ),
        ("", "s: Str, t: Str", "s, t", "`s` and `t` differ"),
        (
            "",
            "s: Str",
            r#"Str/concat(s, "a"), Str/concat(s, "b")"#,
            r#"`"a"` and `"b"` differ, with `Str/concat` unfolded"#,
        ),
        (
            "",
            "s: Str, t: Str",
            r#"Str/concat(s, "a"), Str/concat(t, "a")"#,
            "`s` and `t` differ, with `Str/concat` unfolded",
        ),
        (
            name,
            "s: Str, n: Nat, m: Nat",
            "name(s, n), name(s, m)",
            "`Nat/to_str(n)` and `Nat/to_str(m)` differ, with `name` unfolded",
        ),
        (
            sealed,
            "v: m/Sealed, w: m/Sealed",
            "m/more(v, 1), m/more(w, 1)",
            "`v` and `w` differ, with `m/more` unfolded",
        ),
        (
            sealed,
            "",
            "m/make(1), m/make(2)",
            "`m/make(1)` and `m/make(2)` differ",
        ),
        (
            "",
            "",
            "Duration/of_secs(+1), Duration/of_secs(+2)",
            "`Duration/of_secs(+1)` and `Duration/of_secs(+2)` differ",
        ),
        (
            "",
            "",
            "Set/of_list([1]), Set/of_list([2])",
            "`Set/of_list(@Nat, [1])` and `Set/of_list(@Nat, [2])` differ",
        ),
        (
            open,
            "",
            "Open { inner = 1 }, Open { inner = 2 }",
            "`1` and `2` differ",
        ),
        (
            named,
            "",
            "one, two",
            "`Duration/of_secs(+1)` and `Duration/of_millis(+1500)` differ, with `one` and `two` unfolded",
        ),
        (
            named,
            "",
            "three, Duration/of_secs(+1)",
            "`Duration/of_millis(+1500)` and `Duration/of_secs(+1)` differ, with `three` and `two` unfolded",
        ),
        (
            "",
            "",
            &*late,
            "`\"…a\"` and `\"…b\"` differ, after 64 characters they share",
        ),
        ("", "", "-5, -6", "`-5` and `-6` differ"),
        (
            double,
            "",
            "double(1), 3",
            "`2` and `3` differ, with `double` unfolded",
        ),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Str, Char, List, Eq, Set, Io}
            use /std/time/{Duration}

            ${items}

            def claim(${binders}) -> Eq()(${sides}) => Eq/refl();

            Io/pure(())
            "#,
            items,
            binders,
            sides,
        );
        let error = compile(&source).map(|_| ()).unwrap_err();
        // A fact too wide for its line goes on on the next.
        let facts = error
            .lines()
            .map(|line| line.trim_start_matches(['│', ' ']))
            .collect::<Vec<_>>()
            .join(" ");

        assert!(facts.contains(parted), "`{sides}`: {error}");
        assert_eq!(facts.matches("` differ").count(), 1, "`{sides}`: {error}");
        assert_eq!(
            facts.contains("` differ, with `"),
            parted.contains(", with `"),
            "`{sides}`: {error}"
        );
        assert!(!facts.contains("0x["), "`{sides}`: {error}");
    }

    // Inside a literal's own arm its value's field is known, and the value is still the name its reader wrote.
    for (carrier, literal) in [("Str", "\"\""), ("Char", "'a'")] {
        let source = fill!(
            r#"
            use /std/{Nat, Str, Char, Eq, Io}

            def claim(s: ${carrier}, t: ${carrier}) -> Nat =>
                match s
                | ${literal} => let p: Eq()(s, t) = Eq/refl(); 0
                | _ => 1
                end;

            Io/pure(())
            "#,
            carrier,
            literal,
        );
        let error = compile(&source).map(|_| ()).unwrap_err();

        assert!(error.contains("`s` and `t` differ"), "`{literal}`: {error}");
    }
}

/// A character is told as the literal it was written as, in a side and in a bound, as a text is, and by its escape where it closes its literal or no reader sees it.
#[test]
fn a_character_is_told_as_its_literal() {
    for (program, told) in [
        (
            "def claim() -> Eq()('a', 'b') => Eq/refl();",
            "expected: `Eq(@Char)('a', 'b')`",
        ),
        (
            r"def claim() -> Eq()('\'', '\u{0}') => Eq/refl();",
            r"expected: `Eq(@Char)('\'', '\u{0}')`",
        ),
        (
            "def d(k: Char, @h: Holds(k == 'a')) -> Nat => 0; def _n: Nat = d('b');",
            "nothing discharged `Holds('b' == 'a')`",
        ),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Char, Eq, Io}
            use /std/Bool/{Holds}

            ${program}

            Io/pure(())
            "#,
            program,
        );
        let error = compile(&source).map(|_| ()).unwrap_err();

        assert!(error.contains(told), "`{program}`: {error}");
        assert!(!error.contains("code"), "`{program}`: {error}");
    }
}

#[test]
fn a_mismatch_leaves_an_explicit_nominal_parameter_unmarked() {
    // The other side of the same rule: `Option(A : Type)` declares its parameter explicit, so `Option(Nat)` is already what a use site writes and gains no mark. A blanket "parameters are implicit" rule would have spelled this `Option(@Nat)`.
    let source = r#"
        use /std/{Nat, Option, Bool}
        def o : Option(Nat) = Option/some(true);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("inferred: `Option(Bool)`") && error.contains("expected: `Option(Nat)`"),
        "explicit parameter wrongly marked: {error}"
    );
}

#[test]
fn a_mismatch_marks_an_implicit_struct_parameter() {
    // Structures take the same marks through the same table, which holds every type former's.
    let source = r#"
        use /std/{Nat, Str}
        pub struct Box(@A : Type) : pub Type { it : A }
        def f : Str = Box { it = 1 };
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("inferred: `Box(@Nat)`"),
        "implicit struct parameter not marked: {error}"
    );
}

#[test]
fn a_stuck_call_under_a_constructor_is_spelled_by_its_name() {
    // The first induction over a declared type: reducing `add(N/s(k), N/z())` fires the successor arm, and the call the arm built stands in the constructor's payload, headed by the member's name. It is the call `add(k, N/z())` wherever it stands, where a head normalized alone spelled it as the member's body applied on one side and as that body's stuck `match` on the other, beside the name the author wrote; each side is shown as it was written, and the pair they part on is that call against `k`.
    let source = r#"
        use /std/{Eq, Io}

        induct N: Type
        | z()
        | s(N)
        end

        def add(a: N, b: N) -> N =>
            match a | z() => b | s(k) => N/s(add(k, b)) end;

        def step(k: N) -> Eq()(add(N/s(k), N/z()), N/s(add(k, N/z()))) => Eq/refl();

        def wrong(k: N) -> Eq()(add(N/s(k), N/z()), N/s(k)) => step(k);

        Io/pure(())
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();
    assert!(
        error.contains("inferred: `Eq(@N)(add(N/s(k), N/z()), N/s(add(k, N/z())))`")
            && error.contains("expected: `Eq(@N)(add(N/s(k), N/z()), N/s(k))`")
            && error.contains("`add(k, N/z())` and `k` differ"),
        "unexpected report: {error}"
    );
}

#[test]
fn a_mismatch_over_an_applied_head_is_located() {
    // A value body's spine forms are rebuilt by the `!`-hoisting walk rather than routed through the span-stamping lowering entry, so an applied head can reach elaboration unspanned and report with no snippet at all, where the same mismatch over a bare variable reports one; this holds it to the snippet.
    let source = r#"
        use /std/{Nat, Str, Option}
        def bad : Str = Option/some(1);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("Option/some(1)"),
        "no source snippet: {error}"
    );
}

#[test]
fn a_term_that_is_no_type_where_one_is_wanted_is_located_at_itself() {
    // The refusal is raised once the term's own elaboration has returned, so no frame of that term is left to place it: unplaced there, it takes the place of the nearest term around it, the first statement of the chain the annotation stands in, and none at all where the annotation opens the chain.
    let source = r#"
        use /std/{Nat, Byte}
        let first = 1;
        let pair: (Byte, Byte) = (1, 2);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("inferred: `{Type, Type}`")
            && error.contains("let pair: (Byte, Byte) = (1, 2);"),
        "located elsewhere: {error}"
    );
}

#[test]
fn goal_types_spell_negated_equality_as_neq() {
    // `a != b` elaborates to the negation of `Eql`'s `eql`, projected off the operand type's witness; the report folds the negation back to `!=`.
    let source = r#"
        use /std/{Nat, Bool, Eq}
        def claim : Eq()(1 != 2, true) = ?;
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(error.contains("1 != 2"), "unexpected error: {error}");
    assert!(!error.contains("witness"), "unexpected error: {error}");
}

// A report writes a float's comparison by the operator its reader writes, as it writes every other carrier's: `==`, `<` and `<=` are `Flt`'s `Eql` and `Cmp`, `a > b` and `a >= b` are `b < a` and `b <= a`, and a `!=` is the negation of an `==`, which the report folds back. Named instead, as `Flt/eql(a, b)`, each would be a form its reader did not write where the operator is theirs to write, and a `!=` would be shown as the `Bool/xor` it elaborates to.
#[test]
fn a_float_comparison_is_written_by_its_operator() {
    let otherwise = [
        ("a == b", "a == b"),
        ("a != b", "a != b"),
        ("a < b", "a < b"),
        ("a <= b", "a <= b"),
        ("a > b", "b < a"),
        ("a >= b", "b <= a"),
    ]
    .into_iter()
    .filter_map(|(written, shown)| {
        let source = fill!(
            r#"
            use /std/{Flt, Eq}
            def claim(a: Flt, b: Flt) -> Eq()(${written}, true) => Eq/refl();
            /std/Io/pure(())
            "#,
            written,
        );
        let error = compile(&source).map(|_| ()).unwrap_err();

        (!error.contains(&format!("({shown}, true)`")))
            .then(|| format!("`{written}` is not shown as `{shown}`:\n{error}"))
    })
    .collect::<Vec<_>>();

    assert!(otherwise.is_empty(), "{}", otherwise.join("\n"));
}

// A law is called by its path as a program calls it, the dictionary its concept is about left to resolution as the law's own is: `Eql/Lawful` takes the `Eql` it is about as a `use` parameter, so `Eql/Lawful/eq(n, 4, h)` is written so, where a report wrote the witness standing for that parameter by its name, no form a program writes, and printed the term as the compiler holds it.
#[test]
fn a_laws_call_leaves_the_dictionary_its_concept_is_about_to_resolution() {
    let source = r#"
        use /std/{Nat, Eq}
        use /std/ops/{Eql}
        use /std/Bool/{Holds}
        def g(n: Nat, h: Holds(n == 4)) -> Eq()(Eql/Lawful/eq(n, 4, h), Eql/Lawful/eq(n, 4, h)) => ?;
        /std/Io/pure(())
    "#;

    let error = compile(source).map(|_| ()).unwrap_err();

    assert!(
        error.contains("Eql/Lawful/eq(n, 4, h)") && !error.contains("in the compiler's form"),
        "{error}"
    );
}

#[test]
fn a_wide_goal_type_breaks_across_lines_in_the_report() {
    // The report renders terms within a fixed width, so a function type too wide for one line breaks one binder per line, while short goal types (every other goal test) stay on one.
    let source = r#"
        use /std/{Nat}
        def f : (first_argument : Nat, second_argument : Nat, third_argument : Nat, fourth_argument : Nat, fifth_argument : Nat) -> Nat = ?;
        def subject : /std/Nat = f(1, 2, 3, 4, 5);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(
        error.contains("first_argument: Nat,\n"),
        "expected a broken binder list: {error}"
    );
}

#[test]
fn a_hard_error_beside_a_goal_is_reported_with_it() {
    // A goal already registered does not soften a later hard failure, and the failure does not hide the goal: elaboration recovers past the refused item, so the run reports both — the refusal first, then the goal batch — and classifies as the refusal's (`goal::a_goal_beside_a_refusal_classifies_as_mixed`).
    let source = r#"
        use /std/{Nat}
        def m : Nat = ?;
        def bad : Nat = true;
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("type mismatch"), "unexpected error: {error}");
    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(
        error.find("type mismatch") < error.find("└─ [goal]"),
        "the refusal comes first: {error}"
    );
}

/// The reference's own span survives the instance elaboration mints for a polymorphic occurrence: the instance replaces the bare `Var` and carries the occurrence's span, and the mismatch renders with its source snippet and a caret under the reference rather than arriving unlocated.
#[test]
fn a_mismatch_at_a_polymorphic_reference_keeps_its_caret() {
    let source = r#"
        use /std/{Nat}
        def g(A : Type) -> Nat => 0;
        def f : ((Type) -> Type) -> Nat = g;
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    let snippet = error
        .lines()
        .position(|line| line.ends_with("def f : ((Type) -> Type) -> Nat = g;"))
        .unwrap_or_else(|| panic!("the mismatch lost its source snippet: {error}"));
    let caret = error.lines().nth(snippet + 1).unwrap_or_default();
    assert_eq!(
        caret.chars().filter(|c| *c == '^').count(),
        1,
        "the caret under the reference is gone: {error}"
    );
    assert!(
        caret.ends_with('^'),
        "the caret drifted off the reference: {error}"
    );
}

/// A mistake decided where types are known names what is written instead, and only where that is what it is: `()` where a type is expected, and arguments past a call's list where what the call answers is itself a function.
#[test]
fn a_typed_mistake_names_what_is_written_instead() {
    let report = |source: &str| compile(source).map(|_| ()).unwrap_err();

    let unit = report(
        r#"
        use /std/{Io}

        def go() -> Io(()) => Io/pure(());

        go()
    "#,
    );
    assert!(
        unit.contains("the unit type is written `{}`"),
        "unexpected report: {unit}"
    );

    // A tuple that is no unit, where no tuple type is expected, is reported as it was.
    let pair = report(
        r#"
        use /std/{Nat, Io}

        def n: Nat = (1, 2);

        Io/pure(())
    "#,
    );
    assert!(
        pair.contains("unexpected tuple") && !pair.contains("unit type"),
        "unexpected report: {pair}"
    );

    let curried = report(
        r#"
        use /std/{Nat, Fmt}

        Fmt/print("% + % = %\n")(1, 2)
    "#,
    );
    assert!(
        curried.contains("written: 2\n│  `Fmt/print` takes 1 argument")
            && curried.contains("`f(a)(b)`"),
        "unexpected report: {curried}"
    );

    // Where the call answers no function, its arguments are only too many.
    let surplus = report(
        r#"
        use /std/{Nat, Io}

        def double(n: Nat) -> Nat => n + n;
        def four: Nat = double(1, 2);

        Io/pure(())
    "#,
    );
    assert!(
        surplus.contains("written: 2\n│  `double` takes 1 argument")
            && !surplus.contains("`f(a)(b)`"),
        "unexpected report: {surplus}"
    );
}

/// A mismatch at a name a binder hides names the binder beside it: after `@` a lambda reads a binder, so `@Nat` binds a variable that hides `/std/Nat`, and the annotation that reads it is refused with a note at the binder saying so.
#[test]
fn a_mismatch_at_a_binder_hiding_a_name_notes_the_binder() {
    let source = r#"
        use /std/{Nat, Io}

        def f: (@n: Nat, x: Nat) -> Nat = (@Nat, x) => let y: Nat = x; y;

        Io/pure(())
    "#;
    let error = compile(source).map(|_| ()).unwrap_err();

    assert!(
        error.contains("inferred: `/std/Nat`"),
        "unexpected report: {error}"
    );
    assert!(
        error.contains("`Nat` is bound here, hiding `/std/Nat`"),
        "unexpected report: {error}"
    );
}

/// A program's own type is its own whatever it is named: one that stands at the path of the root the compiler keeps to itself is spelled as one named a letter away is, by the name the program writes, and what stands in its module is looked through for what makes a value of it.
#[test]
fn a_programs_own_type_at_the_compilers_path_is_spelled_as_it_is_written() {
    for name in ["sys", "syt"] {
        let source = fill!(
            r#"
            use /std/{Nat, Io}

            struct ${name}: pub Type { n: Nat }
            def of(n: Nat) -> ${name} => ${name} { n = n };
            def wrong: ${name} = 3;

            Io/pure(())
            "#,
            name,
        );
        let error = compile(&source).map(|_| ()).unwrap_err();

        assert!(
            error.contains(&format!("expected: `{name}`"))
                && error.contains(&format!("`of` makes it a `{name}`"))
                && !error.contains("in the compiler's form"),
            "unexpected report: {error}"
        );
    }
}

/// A call of a program's own function is shown as it is written whatever the function is named, one that stands at the path of the root the compiler keeps to itself as one named a letter away, and what it computes is said beside it.
#[test]
fn a_call_of_a_programs_own_function_at_the_compilers_path_is_shown_as_the_call() {
    for name in ["sys", "syt"] {
        let source = fill!(
            r#"
            use /std/{Nat, Eq, Io}

            def ${name}(n: Nat) -> Nat => n + 1;
            def wrong(m: Nat) -> Eq()(${name}(m), 0) => Eq/refl();

            Io/pure(())
            "#,
            name,
        );
        let error = compile(&source).map(|_| ()).unwrap_err();

        assert!(
            error.contains(&format!("expected: `Eq(@Nat)({name}(m), 0)`"))
                && error.contains(&format!("with `{name}` unfolded")),
            "unexpected report: {error}"
        );
    }
}
