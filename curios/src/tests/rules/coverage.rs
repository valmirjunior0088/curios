//! Coverage: an elimination enumerates its constructors, a clash is told from an index that may still meet, and a case the facts in scope refute is left unwritten.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_common::fill,
    curios_elab::Error,
    curios_pipeline::{Judging, test_support::enter_core_text_with_prelude},
};

// Coverage. A missing arm leaves an elimination undefined at that constructor, which is a proof of the goal at an index nothing established. The control writes `none`'s arm.
#[test]
fn an_elimination_must_enumerate_its_constructors() {
    control(
        r#"
        use /std/{Nat, Option}

        def f(o : Option(Nat)) -> Nat =>
            match o
            | some(x) => x
            | none() => 0
            end;

        /std/print(Nat/to_str(f(Option/some(5))))
        "#,
        b"5",
    )
    .refused(&[("            | none() => 0\n", "")])
    .by_elaborator_in(
        "/f",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if indices.is_empty()),
    );
}

// An index pair is impossible only where no value meets it: a truncated difference is zero wherever its subtrahend is at least its minuend, so `x - y` against `0` is no clash. The control's index is a successor, which no value meets zero at.
#[test]
fn a_truncated_difference_against_zero_is_no_clash() {
    control(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{False}

        def absurd(x: Nat, y: Nat, p: Eq()(x + 1, 0)) -> False => match p end;

        /std/print(Nat/to_str(0))
        "#,
        b"0",
    )
    .refused(&[("Eq()(x + 1, 0)", "Eq()(x - y, 0)")])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// The same over the free monoid: a concatenation of chunks is empty wherever every chunk is, so `[..xs, ..xs]` against `[]` is no clash. The control opens with an element, which no value leaves empty.
#[test]
fn a_concatenation_of_chunks_against_the_empty_list_is_no_clash() {
    control(
        r#"
        use /std/{Nat, Eq, List}
        use /std/Bool/{False}

        def absurd(xs: List(Nat), p: Eq()([1, ..xs], [])) -> False => match p end;

        /std/print(Nat/to_str(0))
        "#,
        b"0",
    )
    .refused(&[("[1, ..xs]", "[..xs, ..xs]")])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// `j + j` is `0` at `j = 0` and a successor everywhere else, so neither case's target clashes with it and each arm is written. `curios_cert`'s `recheck::case_tests` puts the module to the certifier under this name, with `j + 1` as the control a clash excuses. The control writes both arms where `j + j` may meet either target.
#[test]
fn an_arm_absent_where_a_sum_may_meet_its_target_is_refused() {
    let refusals = control(
        r#"
        use /std/{Nat}

        induct Ix: (i: Nat) -> Type
        | zero(): (0)
        | succ(k: Nat): (k + 1)
        end

        pub def only_zero(j: Nat, v: Ix(j + j)) -> Nat => match v | zero() => 0 | succ(k) => 1 end;
        pub def only_succ(j: Nat, v: Ix(j + j)) -> Nat => match v | zero() => 2 | succ(k) => k end;
        pub def excused(j: Nat, v: Ix(j + 1)) -> Nat => match v | succ(k) => k end;

        /std/print(Nat/to_str(only_succ(1, Ix/succ(1))))
        "#,
        b"1",
    )
    .refused(&[(" | succ(k) => 1", ""), ("| zero() => 2 ", "")]);

    for at in ["/only_zero", "/only_succ"] {
        refusals.by_elaborator_in(
            at,
            |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
        );
    }
}

// Conversion concludes a clash of two numbers only where every value of the scrutinee's variables keeps the two apart, and each index below meets its one case's target at some value: a sum with no successor, a product and a truncated difference are each a successor somewhere, a power of a base that may be zero is zero at `a = 0`, and a window, a concatenation of chunks and a fill of unknown count are each empty somewhere. So no arm is excused and each empty match is refused. `curios_cert`'s `recheck::case_tests` puts the module to the certifier under this name, with the controls a clash does excuse beside it. Each control's index clashes with its case's target at every value — `0`, `a * 0` and `0 - (b + 1)` against a successor, a successor against zero, and a window, a run and a fill each opening with or counting a byte against the empty value — so each empty match is excused.
#[test]
fn an_arm_absent_where_a_carriers_index_may_meet_its_target_is_refused() {
    let refusals = control(
        r#"
        use /std/{Nat, Byte, Bytes}
        use /std/Nat/{pow}
        use /std/Bool/{False, Holds}

        induct Ix: (i: Nat) -> Type
        | succ(k: Nat): (k + 1)
        end

        induct Iz: (i: Nat) -> Type
        | zero(): (0)
        end

        induct By: (b: Bytes) -> Type
        | e(): (0x[])
        end

        pub def sum(a: Nat, b: Nat, v: Ix(0)) -> False => match v end;
        pub def product(a: Nat, b: Nat, v: Ix(a * 0)) -> False => match v end;
        pub def difference(a: Nat, b: Nat, v: Ix(0 - (b + 1))) -> False => match v end;
        pub def power(a: Nat, b: Nat, v: Iz(pow(a, b + 1) + 1)) -> False => match v end;
        pub def window(
            xs: Bytes,
            s: Nat,
            l: Nat,
            @p: Holds(s + l <= Bytes/length(xs)),
            v: By(0x[1, ..Bytes/slice(xs, s, l)]),
        ) -> False =>
            match v end;
        pub def chunks(xs: Bytes, ys: Bytes, v: By(0x[1, ..xs])) -> False => match v end;
        pub def fill(n: Nat, c: Byte, v: By(Bytes/replicate(n + 1, c))) -> False => match v end;

        let forged = sum;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("v: Ix(0))", "v: Ix(a + b))"),
        ("Ix(a * 0)", "Ix(a * b)"),
        ("Ix(0 - (b + 1))", "Ix(a - b)"),
        ("pow(a, b + 1) + 1", "pow(a, b + 1)"),
        ("0x[1, ..Bytes/slice(xs, s, l)]", "Bytes/slice(xs, s, l)"),
        ("0x[1, ..xs]", "0x[..xs, ..ys]"),
        ("Bytes/replicate(n + 1, c)", "Bytes/replicate(n, c)"),
        (
            "let forged = sum;",
            "def forged: False = sum(1, 0, Ix/succ(0));",
        ),
    ]);

    for at in [
        "/sum",
        "/product",
        "/difference",
        "/power",
        "/window",
        "/chunks",
        "/fill",
    ] {
        refusals.by_elaborator_in(
            at,
            |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
        );
    }
}

// The control the refusals above would be worthless without: where every value keeps the index apart from the target — a successor against zero, a run opening with a constant byte or a symbolic one, and a fill of a successor count against the empty value — the empty match is excused, and the program runs.
#[test]
fn an_arm_absent_where_a_carriers_index_clashes_with_its_target_is_excused() {
    assert_eq!(
        run(r#"
            use /std/{Nat, Byte, Bytes}
            use /std/Bool/{False}

            induct Iz: (i: Nat) -> Type
            | zero(): (0)
            end

            induct By: (b: Bytes) -> Type
            | e(): (0x[])
            end

            pub def successor(a: Nat, v: Iz(a + 1)) -> False => match v end;
            pub def leading(xs: Bytes, v: By(0x[1, ..xs])) -> False => match v end;
            pub def single(xs: Bytes, c: Byte, v: By(0x[c, ..xs])) -> False => match v end;
            pub def filled(n: Nat, c: Byte, v: By(Bytes/replicate(n + 1, c))) -> False => match v end;

            /std/print("ok")
            "#),
        b"ok"
    );
}

// Irrelevance holds `[Pr/b()]` and `[Pr/a()]` one list, so `Ix/mk()` inhabits `Ix([Pr/b()])` and `forged` types at `False` wherever `absurd` does. A list's elements are terms and not decided values, so two runs whose heads are two of a proposition's constructors are no clash, and `mk` stays mandatory; `apart`'s `[]` against `[Pr/a()]` is a clash of length, which no element is read for, and is excused. `curios_cert`'s `recheck::case_tests` puts the module to the certifier under this name. The control's elements are values, whose constructors clash.
#[test]
fn two_lists_of_proofs_that_irrelevance_holds_one_do_not_clash() {
    control(
        r#"
        use /std/{List}
        use /std/Bool/{False}

        induct Pr: Type
        | a()
        | b()
        end

        induct Ix: (l: List(Pr)) -> Type
        | mk(): ([Pr/a()])
        end

        pub def absurd(v: Ix([Pr/b()])) -> False => match v end;
        pub def apart(v: Ix([])) -> False => match v end;

        let forged = absurd;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("induct Pr: Type", "induct Pr: Prop"),
        (
            "let forged = absurd;",
            "def forged: False = absurd(Ix/mk());",
        ),
    ])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// Two `List` literals of one length are as many positions as a tuple's fields, so a definite clash at one element is a clash of the two, and two literals whose lengths differ clash whatever their elements: the empty match is excused at an element, a length and an element beside a shared one. The control is `two_lists_of_proofs_that_irrelevance_holds_one_do_not_clash`, where the elements are two of a proposition's constructors.
#[test]
fn two_list_literals_apart_in_an_element_or_in_length_clash() {
    assert_eq!(
        run(r#"
            use /std/{Nat, Eq}
            use /std/Bool/{False}

            pub def element(e: Eq()([0], [1])) -> False => match e end;
            pub def length(e: Eq()([0], [1, 2])) -> False => match e end;
            pub def beside(x: Nat, e: Eq()([0, x], [1, x])) -> False => match e end;

            /std/print("ok")
            "#),
        b"ok"
    );
}

// Two `List` literals of one length are decided pointwise and two whose lengths differ by their lengths, and neither reads a clash where a value meets the case: two of a proposition's constructors are one value wherever they stand, in a list, in a pair or forced twice, and a chunk and a window hold lengths no literal fixes. `curios_cert`'s `recheck::case_tests` puts the module to the certifier under this name. The control's elements are values of a type, whose constructors clash, each list index faces the empty list, which a run opening with an element is longer than, and the symbolic run forced beside a literal byte is two bytes long.
#[test]
fn two_lists_that_meet_their_case_at_some_value_are_no_clash() {
    let refusals = control(
        r#"
        use /std/{List, Nat, Byte, Bytes}
        use /std/Bool/{False, Holds}

        induct Pr: Type
        | a()
        | b()
        end

        induct Ix: (l: List(Pr)) -> Type
        | mk(): ([Pr/a(), Pr/b()])
        end

        induct Mx: (l: List({Pr, Nat})) -> Type
        | mk(): ([(Pr/a(), 0)])
        end

        induct Ln: (l: List(Nat)) -> Type
        | one(): ([])
        end

        induct D: (x: List(Pr), y: List(Pr)) -> Type
        | dup(l: List(Pr)): (l, l)
        end

        induct E: (x: Bytes, y: Bytes) -> Type
        | dup(l: Bytes): (l, l)
        end

        pub def swapped(v: Ix([Pr/b(), Pr/a()])) -> False => match v end;
        pub def mixed(v: Mx([(Pr/b(), 0)])) -> False => match v end;
        pub def open(x: Nat, v: Ln([x])) -> False => match v end;
        pub def spread(x: Nat, xs: List(Nat), v: Ln([x, ..xs])) -> False => match v end;
        pub def window(xs: List(Nat), s: Nat, @p: Holds(s + 1 <= List/length(xs)), v: Ln([0, ..List/slice(xs, s, 1)])) -> False =>
            match v end;
        pub def twice(v: D([Pr/a()], [Pr/b()])) -> False => match v end;
        pub def bytes(c: Byte, v: E(0x[c, c], 0x[1])) -> False => match v end;

        let forged = swapped;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("induct Pr: Type", "induct Pr: Prop"),
        ("| one(): ([])", "| one(): ([0])"),
        ("Ln([0, ..List/slice(xs, s, 1)])", "Ln(List/slice(xs, s, 1))"),
        ("E(0x[c, c], 0x[1])", "E(0x[c], 0x[1])"),
        ("let forged = swapped;", "def forged: False = swapped(Ix/mk());"),
    ]);

    for at in [
        "/swapped", "/mixed", "/open", "/spread", "/window", "/twice", "/bytes",
    ] {
        refusals.by_elaborator_in(
            at,
            |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
        );
    }
}

// A natural's split has two cases, `0` and a successor, and arms that write `0` alone cover no successor: `f(3)` reaches no arm, the least such value being `1`. Refused rather than compiled with nothing to take that case. The control writes the successor's arm.
#[test]
fn a_successor_no_arm_writes_is_refused() {
    control(
        r#"
        use /std/{Nat}

        def f(n: Nat) -> Nat =>
            match n
            | 0 => 0
            | m + 1 => m
            end;

        /std/print(Nat/to_str(f(3)))
        "#,
        b"2",
    )
    .refused(&[("            | m + 1 => m\n", "")])
    .by_elaborator_in(
        "/f",
        |error| matches!(error, Error::MatrixUncovered { value, indices, .. } if indices.is_empty() && value == "1"),
    );
}

// A string has no last case: past the bytes every string arm writes there is a string none of them matches, so a match over strings is covered only by a final arm. Without one, `f("a")` reaches no arm, and a split of the bytes would need an arm at the cons no row wrote. The control writes the final arm.
#[test]
fn a_string_dispatch_is_covered_only_by_a_final_arm() {
    control(
        r#"
        use /std/{Nat, Str}

        def f(s: Str) -> Nat =>
            match s
            | "" => 0
            | _ => 1
            end;

        /std/print(Nat/to_str(f("a")))
        "#,
        b"1",
    )
    .refused(&[("            | _ => 1\n", "")])
    .by_elaborator_in(
        "/f",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if indices.is_empty()),
    );
}

// A character's literal dispatches as its code point, so over a `Nat` `'a'` and `97` are one case, and the arm written second is one no value reaches: the dispatch takes the first arm at `97`, and a duplicate check that told the two spellings apart would leave a reader an arm the compiled match never takes. The control writes `98`, another case.
#[test]
fn a_character_and_its_code_point_are_one_case() {
    control(
        r#"
        use /std/{List, Nat, Str}

        def f(n: Nat) -> Nat =>
            match n
            | 'a' => 1
            | 98 => 2
            | _ => 0
            end;

        /std/print(Str/join(List/map([f(97), f(98), f(0)], Nat/to_str), " "))
        "#,
        b"1 2 0",
    )
    .refused(&[("| 98 => 2", "| 97 => 2")])
    .by_elaborator_in("/f", |error| {
        matches!(error, Error::MatrixDuplicateRow { .. })
    });
}

// A default named as a constructor of the family the arms take apart binds every value they leave under the constructor's name, where its writer meant the case: `| none =>` after `| some(x) =>` is refused, naming the case as a pattern writes it. Any other name binds the rest — under a head that is a name, which it renames, and under one that is an expression, whose value it alone names — a literal's dispatch names no constructor, so over one a constructor's name binds too, and a default over a tuple binds the whole, which no constructor of a field's family is. The control writes the case, `| none() =>`.
#[test]
fn a_default_named_as_a_constructor_is_refused() {
    control(
        r#"
        use /std/{List, Nat, Option, Str}

        def f(o: Option(Nat)) -> Nat =>
            match o
            | some(x) => x
            | none() => 0
            end;

        def g(o: Option(Nat)) -> Nat =>
            match o
            | some(x) => x + 1
            | other => 7
            end;

        def h(n: Nat) -> Nat =>
            match n + 1
            | 1 => 0
            | m => m * 2
            end;

        def k(n: Nat) -> Nat =>
            match n
            | 0 => 5
            | none => none + 1
            end;

        def both(o: Option(Nat), n: Nat) -> Nat =>
            match (o, n)
            | (some(x), _) => x
            | none => none.1
            end;

        /std/print(Str/join(List/map([f(Option/some(1)), f(Option/none()), g(Option/some(1)), g(Option/none()), h(0), h(2), k(0), k(3), both(Option/some(8), 9), both(Option/none(), 9)], Nat/to_str), " "))
        "#,
        b"1 0 2 7 0 6 5 4 8 9",
    )
    .refused(&[("| none() => 0", "| none => 0")])
    .by_elaborator_in("/f", |error| {
        matches!(
            error,
            Error::MatrixDefaultNamesAConstructor { binder, constructor }
                if binder == "none" && constructor == "none()"
        )
    });
}

// A case the facts in scope refute is left unwritten. Over a vector of three the list holds three elements, so the run of three is the match's one arm, and each leaf no arm reaches — the empty list, one element, two, and four or more — is closed by the contradiction the facts prove there, as `match prove(@False) end` written there would be. The refusal loosens the count, under which nothing refutes the empty list, and names the facts it read.
#[test]
fn a_run_the_facts_refute_is_left_unwritten() {
    control(
        r#"
        use /std/{Nat, List}

        def sum(r: List/Sized(Nat, 3)) -> Nat =>
            match r.list | [a, b, c] => a + b + c end;

        /std/print(Nat/to_str(sum(List/Sized/of([1, 2, 3]))))
        "#,
        b"6",
    )
    .refused(&[("r: List/Sized(Nat, 3)", "@n: Nat, r: List/Sized(Nat, n)")])
    .by_elaborator_in("/sum", |error| {
        matches!(error, Error::MatrixUncovered { value, refusal, .. }
            if value == "[]" && !refusal.considered().is_empty())
    });
}

// A dispatch on the literals written takes any other value at a binder, and where no row writes one, the facts may refute every other value: under `n < 3` the arms for `0`, `1` and `2` cover `n`, the leaf past them closed under the failure of each key's test. The refusal loosens the bound, which leaves `3` to no arm.
#[test]
fn a_dispatch_whose_other_values_the_facts_refute_needs_no_binder() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        def pick(n: Nat, @q: Holds(n < 3)) -> Nat =>
            match n
            | 0 => 10
            | 1 => 11
            | 2 => 12
            end;

        /std/print(Nat/to_str(pick(2)))
        "#,
        b"12",
    )
    .refused(&[("Holds(n < 3)", "Holds(n < 4)")])
    .by_elaborator_in("/pick", |error| {
        matches!(error, Error::MatrixUncovered { value, refusal, .. }
            if value == "3" && !refusal.considered().is_empty())
    });
}

// A constructor no row names is entered as its arm would be, the scrutinee refined to it, so a fact about the scrutinee is read at the case: `Holds(Option/is_some(o))` is `False` at `none()`, which closes that case. The refusal drops the fact.
#[test]
fn a_constructor_the_facts_refute_is_left_unwritten() {
    control(
        r#"
        use /std/{Nat, Option}
        use /std/Bool/{Holds}

        def unwrap(o: Option(Nat), @q: Holds(Option/is_some(o))) -> Nat =>
            match o | some(x) => x end;

        /std/print(Nat/to_str(unwrap(Option/some(7))))
        "#,
        b"7",
    )
    .refused(&[(", @q: Holds(Option/is_some(o))", "")])
    .by_elaborator_in("/unwrap", |error| {
        matches!(error, Error::MatrixUncovered { value, indices, .. } if indices.is_empty() && value == "none()")
    });
}

// A case its scrutinee's own type refutes is closed by its arm's own search. In its own arm `h` is `refl` at `Eq()(g(n), g(n))`, the case's type, so the equation it was declared at, `g(n) = g(n) + 1`, is stated there by the scrutinee bound once more around the match at its declared type, which both checkers type the proof under. An equation between two sums, one over a field read, one a payload of an outer match states, one an alias of the scrutinee states, and one beside a fact that waits on a later line stand the same way. The refusal's equation is one the facts do not refute.
#[test]
fn a_case_its_scrutinees_own_type_refutes_is_left_unwritten() {
    control(
        r#"
        use /std/{Nat, Eq, Option}
        use /std/Bool/{False, Holds}

        struct Point: Type { x: Nat }

        def never(g: (Nat) -> Nat, n: Nat, h: Eq()(g(n), g(n) + 1)) -> False =>
            match h end;

        def apart(g: (Nat) -> Nat, n: Nat, h: Eq()(g(n) + 2, g(n))) -> False =>
            match h end;

        def read(p: Point, h: Eq()(p.x, p.x + 1)) -> False =>
            match h end;

        def inner(g: (Nat) -> Nat, m: Nat, o: Option(Eq()(g(m) + 3, g(m)))) -> Nat =>
            match o | none() => 0 | some(e) => match e end end;

        def aliased(g: (Nat) -> Nat, m: Nat, h: Eq()(g(m), g(m) + 4)) -> False =>
            let c = h;
            match c end;

        struct Tag(n: Nat): Type { mark: Nat }
        def tagged(@n: Nat) -> Tag(n) => Tag { mark = 0 };
        def late(x: Nat, g: (Nat) -> Nat, bounded: (@n: Nat, tag: Tag(n)) -> {at: Nat, ok: Holds(x <= n)}, e: Eq()(g(x), g(x) + 5)) -> Nat =>
            let tag = tagged();
            let h = bounded(tag);
            let answered: Nat = match e end;
            let _known: Tag(1) = tag;
            answered;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Eq()(g(n), g(n) + 1)", "Eq()(g(n), g(n + 1))")])
    .by_elaborator_in("/never", |error| {
        matches!(error, Error::MatrixUncovered { value, indices, .. } if !indices.is_empty() && value == "refl()")
    });
}

// A truth value no arm writes is a case like any other: under `n <= 10`, `n > 20` is never `true`, so the `false` arm is the whole match. The refusal loosens the bound to one `n > 20` can pass.
#[test]
fn a_truth_value_the_facts_refute_is_left_unwritten() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        def clamp(n: Nat, @q: Holds(n <= 10)) -> Nat =>
            match n > 20
            | false => n
            end;

        /std/print(Nat/to_str(clamp(4)))
        "#,
        b"4",
    )
    .refused(&[("Holds(n <= 10)", "Holds(n <= 30)")])
    .by_elaborator_in("/clamp", |error| {
        matches!(error, Error::MatrixUncovered { value, refusal, .. }
            if value == "true" && !refusal.considered().is_empty())
    });
}

// A natural's successor case is closed where the facts refute every successor: under `n == 0` the `0` arm is the whole match. The refusal loosens the fact to one a successor meets, and names `1`, the least of them.
#[test]
fn a_successor_the_facts_refute_is_left_unwritten() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        def only(n: Nat, @q: Holds(n == 0)) -> Nat =>
            match n
            | 0 => 7
            end;

        /std/print(Nat/to_str(only(0)))
        "#,
        b"7",
    )
    .refused(&[("Holds(n == 0)", "Holds(n <= 1)")])
    .by_elaborator_in("/only", |error| {
        matches!(error, Error::MatrixUncovered { value, refusal, .. }
            if value == "1" && !refusal.considered().is_empty())
    });
}

// A guarded arm with no arm after it leaves what its guard refuses to no arm, a leaf like any other: a lone condition's failure is a fact there, so under `n < 3` the failure of `k < 5` is refuted and the guarded arm is the whole match. The refusal loosens the bound past the guard's.
#[test]
fn a_guard_the_facts_decide_needs_no_arm_after_it() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        def small(n: Nat, @q: Holds(n < 3)) -> Nat =>
            match n
            | k, k < 5 => k
            end;

        /std/print(Nat/to_str(small(2)))
        "#,
        b"2",
    )
    .refused(&[("Holds(n < 3)", "Holds(n < 9)")])
    .by_elaborator_in("/small", |error| {
        matches!(error, Error::MatrixGuarded { refusal, .. } if !refusal.considered().is_empty())
    });
}

// A guard that a guard around it already decided is one case, so the other may be left out: either way about, and with an operation in the arm that is written. A guard those around it leave open keeps both its cases.
#[test]
fn a_case_a_guard_around_it_decided_is_left_unwritten() {
    let program = control(
        r#"
        use /std/{Nat, print}

        def below(n: Nat) -> Nat =>
            match 1 < n | true => 0 | false => match 1 < n | false => n end end;

        def above(n: Nat) -> Nat =>
            match 1 < n | true => match 1 < n | true => 10 / n end | false => 0 end;

        print(Nat/to_str(below(1) + above(5)))
        "#,
        b"3",
    );

    for (at, edit) in [
        (
            "/below",
            (
                "match 1 < n | false => n end",
                "match 0 < n | false => n end",
            ),
        ),
        (
            "/above",
            (
                "match 1 < n | true => 10 / n end",
                "match 2 < n | true => 10 / n end",
            ),
        ),
    ] {
        program.refused(&[edit]).by_elaborator_in(
            at,
            |error| matches!(error, Error::MatrixUncovered { indices, .. } if indices.is_empty()),
        );
    }
}

// A guard is a fact in the arms of a match on a variable it names: the case that puts a value for the variable the guard is false at is left to no arm, of a list, a number, a family whose case solves the number, a match under another on the way, a guard the same match reads ahead of the variable, and one written as a condition. In that case the guard computes, so what the arm around assumed is bound around the match. Each refusal asks a guard that says nothing of the case.
#[test]
fn a_case_a_guard_over_its_variable_rules_out_is_left_unwritten() {
    let program = control(
        r#"
        use /std/{Nat, List, print}

        induct Tag: (Nat) -> Type
        | zero(): (0)
        | past(n: Nat): (n + 1)
        end

        def rest(xs: List(Nat)) -> Nat =>
            match 0 < List/length(xs) | false => 0 | true => match xs | [_, ..t] => List/length(t) end end;

        def before(n: Nat) -> Nat =>
            match 0 < n | false => 0 | true => match n | k + 1 => k end end;

        def tagged(n: Nat, t: Tag(n)) -> Nat =>
            match 0 < n | false => 0 | true => match t | past(k) => k end end;

        def after(n: Nat, m: Nat) -> Nat =>
            match 0 < n + m
            | false => 0
            | true => match m | 0 => match n | k + 1 => k end | _ + 1 => 7 end
            end;

        def paired(n: Nat) -> Nat =>
            match (0 < n, n) | (false, _) => 0 | (true, k + 1) => k end;

        def headless(n: Nat) -> Nat =>
            match | 0 < n => match n | k + 1 => k end | _ => 0 end;

        print(
            Nat/to_str(
                rest([1, 2, 3]) + before(11) + tagged(101, Tag/past(100)) + after(1001, 0)
                    + paired(10001) + headless(100001)))
        "#,
        b"111112",
    );

    for (at, edit) in [
        ("/rest", ("0 < List/length(xs)", "List/length(xs) < 9")),
        (
            "/before",
            (
                "match 0 < n | false => 0 | true => match n",
                "match n < 9 | false => 0 | true => match n",
            ),
        ),
        (
            "/tagged",
            (
                "match 0 < n | false => 0 | true => match t",
                "match n < 9 | false => 0 | true => match t",
            ),
        ),
        ("/after", ("0 < n + m", "n + m < 9")),
        ("/paired", ("match (0 < n, n)", "match (n < 9, n)")),
        ("/headless", ("match | 0 < n", "match | n < 9")),
    ] {
        program
            .refused(&[edit])
            .by_elaborator_in(at, |error| matches!(error, Error::MatrixUncovered { .. }));
    }
}

// The guard may name a local no case puts a value for, a type parameter or what the case left out holds: at the case it computes all the same, a comparison, a call, a call that recurses, one a `let` names, and one on a field. Each refusal asks a guard that holds at the case left out.
#[test]
fn a_case_a_guard_rules_out_is_left_unwritten_whatever_else_the_guard_names() {
    let program = control(
        r#"
        use /std/{Nat, Bool, List, Option, print}

        def rest(@A: Type, xs: List(A)) -> Nat =>
            match 0 < List/length(xs) | false => 0 | true => match xs | [_, ..t] => List/length(t) end end;

        def held(@A: Type, o: Option(A), f: (A) -> Nat) -> Nat =>
            match Option/is_some(o) | false => 0 | true => match o | some(x) => f(x) end end;

        def none_of(o: Option(Nat)) -> Nat =>
            match Option/is_none(o) | false => 0 | true => match o | none() => 100 end end;

        def any_of(@A: Type, xs: List(A), pred: (A) -> Bool) -> Nat =>
            match List/any(xs, pred) | false => 0 | true => match xs | [_, ..t] => 1000 + List/length(t) end end;

        def sized(@A: Type, xs: List(A)) -> Nat =>
            let size = List/length(xs);
            match 0 < size | false => 0 | true => match xs | [_, ..t] => 10000 + List/length(t) end end;

        def field(p: {Option(Nat), Nat}) -> Nat =>
            match Option/is_some(p.0) | false => 0 | true => match p.0 | some(x) => x end end;

        def named(n: Nat) -> Nat =>
            let some = 0 < n;
            match some | false => 0 | true => match n | k + 1 => k end end;

        print(
            Nat/to_str(
                rest([1, 2, 3]) + held(Option/some(10), (x) => x) + none_of(Option/none())
                    + any_of([5], (x) => x == 5) + sized([7]) + field((Option/some(100000), 0))
                    + named(1000001)))
        "#,
        b"1111112",
    );

    for (at, edit) in [
        ("/rest", ("0 < List/length(xs)", "List/length(xs) < 9")),
        ("/named", ("let some = 0 < n", "let some = n < 9")),
        (
            "/held",
            ("match Option/is_some(o)", "match Option/is_none(o)"),
        ),
        (
            "/none_of",
            ("match Option/is_none(o)", "match Option/is_some(o)"),
        ),
        (
            "/any_of",
            (
                "match List/any(xs, pred)",
                "match Bool/not(List/any(xs, pred))",
            ),
        ),
        ("/sized", ("match 0 < size", "match size < 9")),
        (
            "/field",
            ("match Option/is_some(p.0)", "match Option/is_none(p.0)"),
        ),
    ] {
        program
            .refused(&[edit])
            .by_elaborator_in(at, |error| matches!(error, Error::MatrixUncovered { .. }));
    }
}

// A guard is asked of a case where what the case states reaches it, and it may do so through what another arm stands a term for, or from outside the dispatch the case is read at. One too dear for the first asking neither ends the match nor keeps another guard from closing the case. Each refusal asks a guard that holds at the case left out.
#[test]
fn a_guard_is_asked_of_each_case_that_may_move_it_and_of_no_other() {
    let program = control(
        r#"
        use /std/{Nat, List, Option, print}

        def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;

        def through(p: {Option(Nat), Nat}) -> Nat =>
            match p.0
            | none() => 0
            | some(x) => match 0 < Option/unwrap_or(p.0, 0) | false => 0 | true => match x | k + 1 => k end end
            end;

        def outside(@A: Type, xs: List(A), o: Option(Nat)) -> Nat =>
            match 0 < List/length(xs)
            | false => 0
            | true => match (xs, o) | ([], some(_)) => 0 | ([_, .._], some(n)) => n | ([_, .._], none()) => 10 end
            end;

        def beside(n: Nat) -> Nat =>
            match 0 < n
            | false => 0
            | true => match slow(20000 - n) | 0 => match n | k + 1 => k end | _ + 1 => 0 end
            end;

        print(Nat/to_str(through((Option/some(8), 0)) + outside([1], Option/none())))
        "#,
        b"17",
    );

    for (at, edit) in [
        (
            "/through",
            (
                "0 < Option/unwrap_or(p.0, 0)",
                "Option/unwrap_or(p.0, 0) < 9",
            ),
        ),
        ("/outside", ("0 < List/length(xs)", "List/length(xs) < 9")),
        ("/beside", ("match 0 < n", "match n < 9")),
    ] {
        program
            .refused(&[edit])
            .by_elaborator_in(at, |error| matches!(error, Error::MatrixUncovered { .. }));
    }
}

// A guard long to compute still rules its case out: one the first asking does not compute is asked again on more, up to its declaration's budget, so nothing but `--budget` decides it. Where that runs out as well, whether the guard would end or not, the refusal names the case first, then the guard and both ways out. The refusal's guard is as long to compute and holds at the case, so no budget is told of it.
#[test]
fn a_guard_long_to_compute_rules_its_case_out_within_the_budget() {
    let program = |rounds: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, print}

            induct Msg: pub Type | ask() | tell() end

            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def urgent(x: Msg) -> Bool =>
                match x
                | ask() => match slow(${rounds}) | 0 => false | _ + 1 => true end
                | tell() => true
                end;
            def f(x: Msg) -> Nat =>
                match urgent(x) | true => match x | tell() => 1 end | false => 0 end;

            print(Nat/to_str(f(Msg/tell())))
            "#,
            rounds
        )
    };

    control(&program("20000"), b"1")
        .refused(&[(
            "| 0 => false | _ + 1 => true end",
            "| 0 => true | _ + 1 => false end",
        )])
        .by_elaborator_in("/f", |error| {
            matches!(error, Error::MatrixUncovered { value, uncomputed: None, .. }
                if value == "ask()")
        });

    for rounds in ["20000", "100000000"] {
        let report = typecheck_within(100_000, &program(rounds))
            .expect_err("the guard is longer than the budget");
        assert!(
            report.contains(
                "missing arm\n│  no arm matches `ask()`\n│  a guard may rule this case out, but it takes too long to compute\n│  the guard: `urgent(x)`\n│  this takes more reduction work than a declaration may spend\n│  the budget is 100000 units\n│  `--budget` allows more\n│  write an arm for the case"
            ) && !report.contains("budget spent")
                && !report.contains("ran out"),
            "{rounds}: {report}"
        );
    }
}

// What a match leaves a case out on is computed, since it may rule that case out, and where that takes more than the budget the report says what spares it: an arm for every case, with which nothing computes it.
#[test]
fn a_value_too_long_to_compute_is_said_to_be_spared_by_every_arm() {
    let within = |body: &str| {
        typecheck_within(
            100_000,
            &fill!(
                r#"
                use /std/{Nat, Bool, print}

                induct Msg: pub Type | ask() | tell() end

                def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
                def slowly(x: Msg, m: Nat) -> Bool =>
                    match x
                    | ask() => match slow(100000000) | 0 => 0 < m | _ + 1 => true end
                    | tell() => false
                    end;
                def f(x: Msg, m: Nat) -> Nat => ${body};

                print("ok")
                "#,
                body
            ),
        )
    };

    for (arms, lacking, value) in [
        (
            "match x | ask(), slowly(x, m) => 1 | tell() => 2",
            "| ask() => 3",
            "slowly(x, m)",
        ),
        (
            "match slow(100000000) | 0 => m",
            "| _ + 1 => 1",
            "slow(100000000)",
        ),
    ] {
        within(&format!("{arms} {lacking} end"))
            .unwrap_or_else(|report| panic!("{value}, every arm written: {report}"));

        let report = within(&format!("{arms} end")).expect_err("the value is past the budget");
        assert!(
            report.contains(&format!(
                "budget spent\n│  reducing: `{value}`\n│  a match with an arm for every case does not need it\n"
            )),
            "{value}: {report}"
        );
    }
}

// A guard that never ends keeps none over other names from closing a case. It waits on `n` until an arm inside it puts `0` there, and the one over `x` that rules the case out is computed at the second asking, whichever of the two is written outside. Where the one over `x` holds at the case the arm is missing, and neither is blamed for it: the slow one is over another name, and the report that asked it says that it ran out.
#[test]
fn a_guard_that_never_ends_keeps_none_over_other_names_from_closing_a_case() {
    let program = |at_ask: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, print}

            induct Msg: pub Type | ask() | tell() end

            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def endless(n: Nat) -> Bool =>
                match n
                | 0 => match slow(100000000) | 0 => true | _ + 1 => false end
                | _ + 1 => true
                end;
            def urgent(x: Msg) -> Bool =>
                match x
                | ask() => match slow(20000) | 0 => ${at_ask} | _ + 1 => true end
                | tell() => true
                end;
            def outside(x: Msg, n: Nat) -> Nat =>
                match endless(n)
                | true =>
                    match urgent(x)
                    | true => match n | 0 => match x | tell() => 1 end | _ + 1 => 0 end
                    | false => 0
                    end
                | false => 0
                end;
            def inside(x: Msg, n: Nat) -> Nat =>
                match urgent(x)
                | true =>
                    match endless(n)
                    | true => match n | 0 => match x | tell() => 1 end | _ + 1 => 0 end
                    | false => 0
                    end
                | false => 0
                end;

            print("ok")
            "#,
            at_ask
        )
    };

    typecheck_within(2_000_000, &program("false")).expect("`urgent(x)` rules `ask()` out");

    let report =
        typecheck_within(2_000_000, &program("true")).expect_err("no guard rules `ask()` out");
    assert!(
        report.contains("missing arm\n│  no arm matches `ask()`")
            && report.contains("this report ran out of its budget")
            && !report.contains("may rule this case out"),
        "{report}"
    );
}

// A local that two arms together know the case of, one by what it solved and one by its equation, leaves the other cases unwritten: the scrutinee is asked by what it stands for, though it is written as a name. With no arm around it the same match misses a case.
#[test]
fn a_local_two_arms_know_the_case_of_leaves_the_others_unwritten() {
    control(
        r#"
        use /std/{Nat, Eq, print}

        def h(y: Nat) -> Nat => match y | 0 => 0 | k + 1 => h(k) + 1 end;
        def f(x: Nat, y: Nat, e: Eq()(x, h(y))) -> Nat =>
            match e
            | refl() => match h(y) | 0 => match x | 0 => 1 end | _ + 1 => 2 end
            end;

        print(Nat/to_str(f(0, 0, Eq/refl())))
        "#,
        b"1",
    )
    .refused(&[(
        "match h(y) | 0 => match x | 0 => 1 end | _ + 1 => 2 end",
        "match x | 0 => 1 end",
    )])
    .by_elaborator_in("/f", |error| matches!(error, Error::MatrixUncovered { .. }));
}

// A report names a guard once, though it is matched again through a definition or written with a concept's operator, and names none that no case of the match may move: `endless(m)` waits on `m` whatever `x` is.
#[test]
fn a_guard_is_named_once_and_only_where_a_case_may_move_it() {
    let program = |[outside, inside]: [&str; 2]| {
        fill!(
            r#"
            use /std/{Nat, Bool, print}

            induct Msg: pub Type | ask() | tell() end

            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def counted(x: Msg) -> Nat => match x | ask() => slow(100000000) | tell() => 0 end;
            def endless(x: Msg) -> Bool => match counted(x) | 0 => true | _ + 1 => false end;
            def f(x: Msg, m: Msg) -> Nat =>
                match ${outside}
                | true => ${inside}
                | false => 0
                end;

            print("ok")
            "#,
            outside,
            inside
        )
    };

    for (guarded, named) in [
        (
            [
                "endless(x)",
                "let again = endless(x); match again | true => match x | tell() => 1 end end",
            ],
            "endless(x)",
        ),
        (
            [
                "endless(m)",
                "match endless(x) | true => match x | tell() => 1 end | false => 0 end",
            ],
            "endless(x)",
        ),
        (
            [
                "endless(m)",
                "match counted(x) <= 3 | true => match x | tell() => 1 end | false => 0 end",
            ],
            "counted(x) <= 3",
        ),
    ] {
        let report = typecheck_within(2_000_000, &program(guarded))
            .expect_err("no guard rules `ask()` out within the budget");
        let told = format!(
            "│  a guard may rule this case out, but it takes too long to compute\n│  the guard: `{named}`"
        );
        assert!(
            report.contains(&told) && report.matches("may rule this case out").count() == 1,
            "{report}"
        );
    }
}

// A guard that never ends at a case keeps no other from closing it, though the two match on one local and whether or not it names another local as well: the other is proved with neither compared. Where the other holds at the case, the arm is missing, and the slow one alone is named, with how to allow more and the arm to write.
#[test]
fn a_guard_that_never_ends_keeps_none_over_the_matched_local_from_closing_its_case() {
    let program = |rounds: &str, at_ask: &str, [binder, argument]: [&str; 2]| {
        fill!(
            r#"
            use /std/{Nat, Bool, print}

            induct Msg: pub Type | ask() | tell() end

            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def endless(x: Msg${binder}) -> Bool =>
                match x
                | ask() => match slow(${rounds}) | 0 => true | _ + 1 => false end
                | tell() => true
                end;
            def urgent(x: Msg) -> Bool => match x | ask() => ${at_ask} | tell() => true end;
            def outside(x: Msg, n: Nat) -> Nat =>
                match endless(x${argument})
                | true => match urgent(x) | true => match x | tell() => 1 end | false => 0 end
                | false => 0
                end;
            def inside(x: Msg, n: Nat) -> Nat =>
                match urgent(x)
                | true => match endless(x${argument}) | true => match x | tell() => 1 end | false => 0 end
                | false => 0
                end;

            print("ok")
            "#,
            rounds,
            at_ask,
            binder,
            argument
        )
    };

    for named in [["", ""], [", _n: Nat", ", n"]] {
        for rounds in ["3", "100000000"] {
            typecheck_within(2_000_000, &program(rounds, "false", named))
                .unwrap_or_else(|error| panic!("{rounds}: `urgent(x)` rules `ask()` out: {error}"));
        }

        let report = typecheck_within(2_000_000, &program("100000000", "true", named))
            .expect_err("no guard rules `ask()` out within the budget");
        let told = format!("the guard: `endless(x{})`", named[1]);
        assert!(
            report.contains("missing arm\n│  no arm matches `ask()`")
                && report.contains(&told)
                && report.contains("`--budget`")
                && report.contains("write an arm for the case")
                && !report.contains("budget spent"),
            "{report}"
        );
    }
}

// A guard closes its case beside one that never ends whether the slow one is a column of the match or a match of its own around it.
#[test]
fn a_guard_closes_its_case_beside_a_slow_one_in_one_match_and_in_two() {
    let program = |inner: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, print}

            induct Msg: pub Type | ask() | tell() end

            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def endless(x: Msg) -> Bool =>
                match x
                | ask() => match slow(100000000) | 0 => true | _ + 1 => false end
                | tell() => true
                end;
            def urgent(x: Msg) -> Bool => match x | ask() => false | tell() => true end;
            def f(x: Msg) -> Nat =>
                match urgent(x)
                | true => ${inner}
                | false => 0
                end;

            print("ok")
            "#,
            inner
        )
    };

    for inner in [
        "match (endless(x), x) | (true, tell()) => 1 | (false, _) => 0 end",
        "match endless(x) | true => match x | tell() => 1 end | false => 0 end",
    ] {
        typecheck_within(2_000_000, &program(inner))
            .unwrap_or_else(|error| panic!("`{inner}`: `urgent(x)` rules `ask()` out: {error}"));
    }
}

// A guard that computes for a thousand steps ahead of its answer, over a local the match is not on, rules its case out for about what computing it takes, and leaves a match with every case written as cheap: compared at the locals and not over them, each step was put to the guard again.
#[test]
fn a_guard_a_thousand_steps_long_closes_its_case_within_a_small_budget() {
    for rest in ["", "| b1() => 1"] {
        let program = fill!(
            r#"
            use /std/{Nat, Bool, print}

            induct B: pub Type | b0() | b1() end

            def idle(k: Nat, n: Nat) -> Bool => match k | 0 => true | j + 1 => idle(j, n) end;
            def first(b: B, n: Nat) -> Bool =>
                match idle(1000, n)
                | true => match b | b0() => true | b1() => false end
                | false => false
                end;
            def f(b: B, n: Nat) -> Nat =>
                match first(b, n)
                | true => match b | b0() => 0 ${rest} end
                | false => 2
                end;

            print("ok")
            "#,
            rest
        );

        typecheck_within(1_000_000, &program)
            .unwrap_or_else(|error| panic!("with `{rest}` written: {error}"));
    }
}

// A guard that holds a proof resting on another guard is proved where it stands, since no function of its locals alone may state that proof: here the bound of the read is the guard around it.
#[test]
fn a_guard_that_holds_a_proof_of_another_guard_closes_its_case() {
    let program = fill!(
        r#"
        use /std/{Nat, Bool, List, print}

        induct Msg: pub Type | ask() | tell() end

        def picked(x: Msg, n: Nat) -> Bool => match x | ask() => false | tell() => n < 9 end;
        def f(x: Msg, xs: List(Nat), i: Nat) -> Nat =>
            match i < List/length(xs)
            | false => 0
            | true => match picked(x, List/get(xs, i)) | true => match x | tell() => 1 end | false => 0 end
            end;

        print("ok")
        "#
    );
    assert_eq!(typecheck(&program), Ok(()));
}

// A case is named beside one no arm matches only where none matches it either: one a guard too long to compute may rule out is counted among those no arm names. The guard's control ends, and rules the case out.
#[test]
fn a_case_a_guard_may_rule_out_is_counted_beside_a_missing_one_and_not_named() {
    let report = |rounds: &str| {
        let program = fill!(
            r#"
            use /std/{Nat, Bool, print}

            induct Msg: pub Type | ask() | poll() | tell() end

            def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            def urgent(x: Msg) -> Bool =>
                match x
                | ask() => true
                | poll() => match slow(${rounds}) | 0 => false | _ + 1 => true end
                | tell() => true
                end;
            def f(x: Msg) -> Nat =>
                match urgent(x) | true => match x | tell() => 1 end | false => 0 end;

            print(Nat/to_str(f(Msg/tell())))
            "#,
            rounds
        );

        typecheck_within(100_000, &program).expect_err("no arm matches `ask()`")
    };

    let ruled_out = report("3");
    let counted = report("100000000");
    for told in [&ruled_out, &counted] {
        assert!(
            told.contains("missing arm\n│  no arm matches `ask()`") && !told.contains("`poll()`"),
            "{told}"
        );
    }
    assert!(!ruled_out.contains("case more"), "{ruled_out}");
    assert!(counted.contains("no arm names 1 case more"), "{counted}");
}

// The same of a row's one condition: where it holds already no value is left for a row after it.
#[test]
fn a_row_whose_condition_holds_already_leaves_nothing_to_take() {
    control(
        r#"
        use /std/{Nat, print}

        def above(n: Nat) -> Nat =>
            match 1 < n | true => match n | m, 1 < m => m end | false => 0 end;

        print(Nat/to_str(above(5)))
        "#,
        b"5",
    )
    .refused(&[("m, 1 < m => m", "m, 2 < m => m")])
    .by_elaborator_in("/above", |error| {
        matches!(error, Error::MatrixGuarded { .. })
    });
}

// What a scrutinee computes to is known as well, whatever it is of: a comparison of literals, one over a `let` of a literal, one whose variable the arm around it solved and one an arm around it says of a call, a recursion that runs, a number, a literal, a constructor with a payload or with none, and a row's condition. The name an arm gives a part is the part. So is a value that a call answers and that holds what another call computes. The refusals write the arm of a case the value is not at.
#[test]
fn an_arm_a_value_computes_past_is_left_unwritten() {
    let program = control(
        r#"
        use /std/{Nat, Bool, Option, Eq, print}

        def wrap(n: Nat) -> Option(Nat) => Option/some(n);

        def nothing(_: Nat) -> Option(Nat) => Option/none();

        def six(_: Nat) -> Nat => 6;

        def even(n: Nat) -> Bool => match n | 0 => true | 1 => false | p + 2 => even(p) end;

        def check(n: Nat) -> Bool => match n | 0 => false | k + 1 => k < 9 end;

        def refuted(n: Nat) -> Nat => match 2 <= 1 | false => n end;

        def named(n: Nat) -> Nat => let x = 3; match x < 5 | true => n end;

        def solved(n: Nat) -> Nat => match n | 0 => match n < 5 | true => 1 end | _ => 2 end;

        def around(n: Nat) -> Nat =>
            match check(n)
            | true => match n | 0 => 0 | k + 1 => match k < 9 | true => k end end
            | false => 0
            end;

        def run(n: Nat) -> Nat => match even(4) | true => n end;

        def number(n: Nat) -> Nat => match 1 + 1 | k + 1 => n + k end;

        def literal(n: Nat) -> Nat => match six(n) | 6 => n end;

        def called(n: Nat) -> Nat => match wrap(n) | some(y) => let _: Eq()(y, n) = Eq/refl(); y end;

        def held(n: Nat) -> Nat => match wrap(six(n)) | some(y) => y end;

        def empty(n: Nat) -> Nat => match nothing(n) | none() => n end;

        def guarded(n: Nat) -> Nat => match n | m, 1 < 2 => m end;

        print(Nat/to_str(
            refuted(1) + named(10) + solved(0) + around(3) + run(100) + number(1000)
                + literal(10000) + called(100000) + held(7) + empty(1000000) + guarded(10000000)
        ))
        "#,
        b"11111121",
    );

    for (at, written, wrong) in [
        ("/refuted", "2 <= 1 | false", "2 <= 1 | true"),
        ("/named", "x < 5 | true", "x < 5 | false"),
        ("/solved", "n < 5 | true", "n < 5 | false"),
        ("/around", "k < 9 | true", "k < 9 | false"),
        ("/run", "even(4) | true", "even(5) | true"),
        ("/number", "| k + 1 => n + k", "| 0 => n"),
        ("/literal", "| 6 => n", "| 5 => n"),
        (
            "/called",
            "some(y) => let _: Eq()(y, n) = Eq/refl(); y",
            "none() => n",
        ),
        ("/empty", "| none() => n", "| some(y) => y"),
    ] {
        program.refused(&[(written, wrong)]).by_elaborator_in(
            at,
            |error| matches!(error, Error::MatrixUncovered { indices, .. } if indices.is_empty()),
        );
    }
    program
        .refused(&[("m, 1 < 2 => m", "m, 1 < m => m")])
        .by_elaborator_in("/guarded", |error| {
            matches!(error, Error::MatrixGuarded { .. })
        });
}

// What is known of a scrutinee is what it computes to, and never what could be chosen for it: one that comes to an implicit nobody gave is at no case, so an arm left out chooses nothing, and an implicit the scrutinee holds without coming to it is still asked for. The control gives both.
#[test]
fn an_arm_left_out_chooses_no_implicit() {
    let program = control(
        r#"
        use /std/{Nat, Bool, print}

        def pick(@b: Bool, _n: Nat) -> Bool => b;

        def pass(@_b: Bool, _n: Nat) -> Bool => true;

        def picked(n: Nat) -> Nat => match pick(@true, n) | true => n end;

        def passed(n: Nat) -> Nat => match pass(@false, n) | true => n end;

        print(Nat/to_str(picked(3) + passed(4)))
        "#,
        b"7",
    );

    program
        .refused(&[("pick(@true, n)", "pick(n)")])
        .by_elaborator_in("/picked", |error| {
            matches!(
                error,
                Error::UninferredImplicit { .. } | Error::MatrixUncovered { .. }
            )
        });
    for (at, edit) in [
        (
            "/picked",
            (
                "pick(@true, n) | true => n end",
                "pick(n) | true => n | false => 0 end",
            ),
        ),
        ("/passed", ("pass(@false, n)", "pass(n)")),
    ] {
        program.refused(&[edit]).by_elaborator_in(at, |error| {
            matches!(error, Error::UninferredImplicit { .. })
        });
    }
}

// A computed case is a claim the program carries, which the certifier types by its own reduction with no rule for a match that is gone: the elaborator's own term is taken, and the same term claiming `1 < 2` to be `false` is refused by the certifier alone.
#[test]
fn a_computed_case_taken_wrongly_is_refused_by_the_certifier() {
    let written = core_elab(
        r#"
        use /std/{Nat, print}
        def holds(n: Nat) -> Nat => match 1 < 2 | true => n end;
        print(Nat/to_str(holds(1)))
        "#,
    );
    let forged = written.replace("true", "false");
    let certified = |text: &str| {
        enter_core_text_with_prelude(&Judging::default(), text)
            .map(|_| ())
            .map_err(|error| error.to_string())
    };

    assert_ne!(
        written, forged,
        "the term claims what `1 < 2` is:\n{written}"
    );
    assert_eq!(certified(&written), Ok(()), "{written}");
    let refusal = certified(&forged).expect_err("`1 < 2` is not `false`");
    assert!(refusal.starts_with("certifier refusal"), "{refusal}");
}

// Where the value is written in the match, or in the `let` it is on, and holds what a call computes the match stands, and the report of the arm left out does not ask for one it says is never taken: it names the call to bind in place of the match. The controls bind it.
#[test]
fn a_missing_arm_over_what_a_call_computes_names_the_let_that_stands_for_the_match() {
    let source = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Option, print}
            def half(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => k end;
            def taken(n: Nat) -> Nat => ${body};
            print(Nat/to_str(taken(3)))
            "#,
            body
        )
    };

    for body in [
        "match Option/some(half(n)) | some(y) => y end",
        "let o = Option/some(half(n)); match o | some(y) => y end",
    ] {
        let report = error(&source(body));
        assert!(
            report.contains("missing arm")
                && report.contains("name `half(n)` with a `let` in place of the match")
                && !report.contains("may be left out"),
            "{body}:\n{report}"
        );
    }
    for body in [
        "let y = half(n); y",
        "let y = half(n); match Option/some(y) | some(z) => z end",
    ] {
        assert_eq!(run(&source(body)), b"2", "{body}");
    }
}

// Wherever the known case stands among what a match reads: ahead of another column, after one, and as the condition of a row, one that a binder of its own puts under several cases of the rows before it among them, asked at each. The refusals ask each what the guard around it leaves open.
#[test]
fn a_known_case_is_left_unwritten_beside_other_columns() {
    let program = control(
        r#"
        use /std/{Nat, print}

        def ahead(n: Nat, m: Nat) -> Nat =>
            match 1 < n
            | true => match (1 < n, m) | (true, 0) => 1 | (true, k + 1) => k end
            | false => 0
            end;

        def after(n: Nat, m: Nat) -> Nat =>
            match 1 < n
            | true => match (m, 1 < n) | (0, true) => 1 | (k, true) => k end
            | false => 0
            end;

        def several(n: Nat, m: Nat, j: Nat) -> Nat =>
            match 1 < n
            | true => match (m, j) | (0, 0) => 1 | (k, _), 1 < n => k end
            | false => 0
            end;

        print(Nat/to_str(ahead(2, 5) + after(2, 7) + several(2, 5, 0) + several(2, 0, 3)))
        "#,
        b"16",
    );

    for (at, edit) in [
        ("/ahead", ("(1 < n, m)", "(2 < n, m)")),
        ("/after", ("(m, 1 < n)", "(m, 2 < n)")),
    ] {
        program.refused(&[edit]).by_elaborator_in(
            at,
            |error| matches!(error, Error::MatrixUncovered { indices, .. } if indices.is_empty()),
        );
    }
    program
        .refused(&[("(k, _), 1 < n", "(k, _), 2 < n")])
        .by_elaborator_in("/several", |error| {
            matches!(error, Error::MatrixGuarded { .. })
        });
}

// A value a match around it is on, or one that is written out, is at one case, so the others may be left unwritten, whatever it is of: a constructor with a payload or with none, a number, `0`, a literal, a list's two cases, a string of bytes, a call by a name, by an operator and of a function a field holds, a field, a local under another name, one a proof solved, a value inside another. The name an arm gives a part is the part. Each refusal leaves out the case the value is at.
#[test]
fn an_arm_a_value_is_known_not_at_is_left_unwritten() {
    let program = control(
        r#"
        use /std/{Nat, Byte, Bytes, List, Option, Eq, print}

        induct Three: Type | red() | green() | blue(n: Nat) end

        struct Reader: Type { read: (Nat) -> Option(Nat) }

        def payload(o: Option(Nat)) -> Nat =>
            match o | some(x) => match o | some(y) => let _: Eq()(x, y) = Eq/refl(); y end | none() => 0 end;

        def nothing(o: Option(Nat)) -> Nat =>
            match o | some(x) => x | none() => match o | none() => 1 end end;

        def one_of_three(t: Three) -> Nat =>
            match t | green() => match t | green() => 7 end | _ => 0 end;

        def successor(n: Nat) -> Nat =>
            match n | 0 => 0 | k + 1 => match n | j + 1 => let _: Eq()(j, k) = Eq/refl(); j end end;

        def zero(n: Nat) -> Nat => match n | 0 => match n | 0 => 1 end | k + 1 => k end;

        def literal(n: Nat) -> Nat => match n | 3 => match n | 3 => 10 end | _ => 0 end;

        def element(xs: List(Nat)) -> Nat =>
            match xs | [] => 0 | [x, ..r] => match xs | [y, ..s] => let _: Eq()(r, s) = Eq/refl(); y end end;

        def empty(xs: List(Nat)) -> Nat => match xs | [] => match xs | [] => 1 end | [x, .._] => x end;

        def byte(b: Bytes) -> Nat =>
            match b | 0x[] => 0 | 0x[_, .._] => match b | 0x[y, .._] => Byte/to_nat(y) end end;

        def call(g: (Nat) -> Option(Nat)) -> Nat =>
            match g(1) | some(_) => let some(y) = g(1); y | none() => 0 end;

        def operator(x: Nat, y: Nat) -> Nat =>
            match x + y | 0 => 0 | u + 1 => match x + y | w + 1 => let _: Eq()(w, u) = Eq/refl(); w end end;

        def held(r: Reader) -> Nat =>
            match r.read(1) | some(_) => let some(y) = r.read(1); y | none() => 0 end;

        def field(p: {Option(Nat), Nat}) -> Nat =>
            match p.0 | some(_) => let some(y) = p.0; y | none() => 0 end;

        def named(o: Option(Nat)) -> Nat =>
            match o | some(_) => let q = o; let some(y) = q; y | none() => 0 end;

        def solved(o: Option(Nat), e: Eq()(Option/some(3), o)) -> Nat =>
            let refl() = e;
            let some(y) = o;
            y;

        def inside(o: Option(Option(Nat))) -> Nat =>
            match o | some(some(_)) => let some(some(y)) = o; y | _ => 0 end;

        def written(n: Nat) -> Nat => match Option/some(n) | some(y) => y end;

        def bound(n: Nat) -> Nat => let o = Option/some(n); let some(y) = o; y;

        def alone(n: Nat) -> Nat => match [n] | [x, .._] => x end;

        def of_nothing(o: Option(Option(Nat)), e: Eq()(Option/some(Option/none()), o)) -> Nat =>
            let refl() = e;
            let some(p) = o;
            match p | none() => 1 end;

        let some(n) = Option/some(4);
        print(Nat/to_str(
            payload(Option/some(n)) + nothing(Option/none()) + one_of_three(Three/green())
                + successor(3) + zero(0) + literal(3) + element([5]) + empty([]) + byte(0x[0x06])
                + call((i) => Option/some(i)) + field((Option/some(8), 0)) + named(Option/some(9))
                + solved(Option/some(3), Eq/refl()) + inside(Option/some(Option/some(2)))
                + written(20) + bound(30) + operator(2, 3) + alone(40)
                + of_nothing(Option/some(Option/none()), Eq/refl())
                + held(Reader { read = (i) => Option/some(i + 1) })
        ))
        "#,
        b"157",
    );

    for (at, written, wrong) in [
        (
            "/payload",
            "match o | some(y) => let _: Eq()(x, y) = Eq/refl(); y end",
            "match o | none() => 1 end",
        ),
        (
            "/nothing",
            "match o | none() => 1 end",
            "match o | some(y) => y end",
        ),
        (
            "/one_of_three",
            "match t | green() => 7 end",
            "match t | red() => 7 end",
        ),
        (
            "/successor",
            "match n | j + 1 => let _: Eq()(j, k) = Eq/refl(); j end",
            "match n | 0 => 1 end",
        ),
        ("/zero", "match n | 0 => 1 end", "match n | j + 1 => j end"),
        ("/literal", "match n | 3 => 10 end", "match n | 4 => 10 end"),
        (
            "/element",
            "match xs | [y, ..s] => let _: Eq()(r, s) = Eq/refl(); y end",
            "match xs | [] => 1 end",
        ),
        (
            "/empty",
            "match xs | [] => 1 end",
            "match xs | [y, .._] => y end",
        ),
        (
            "/byte",
            "match b | 0x[y, .._] => Byte/to_nat(y) end",
            "match b | 0x[] => 1 end",
        ),
        ("/call", "let some(y) = g(1); y", "let some(y) = g(2); y"),
        (
            "/operator",
            "match x + y | w + 1 => let _: Eq()(w, u) = Eq/refl(); w end",
            "match x + y | 0 => 1 end",
        ),
        (
            "/held",
            "let some(y) = r.read(1); y",
            "let some(y) = r.read(2); y",
        ),
        ("/field", "let some(y) = p.0; y", "let none() = p.0; 1"),
        ("/named", "let some(y) = q; y", "let none() = q; 1"),
        (
            "/solved",
            "            let refl() = e;\n            let some(y) = o;\n            y;",
            "            let refl() = e;\n            let none() = o;\n            1;",
        ),
        (
            "/inside",
            "let some(some(y)) = o; y",
            "let some(none()) = o; 1",
        ),
        (
            "/written",
            "match Option/some(n) | some(y) => y end",
            "match Option/some(n) | none() => 1 end",
        ),
        (
            "/bound",
            "let o = Option/some(n); let some(y) = o; y",
            "let o = Option/some(n); let none() = o; 1",
        ),
        (
            "/alone",
            "match [n] | [x, .._] => x end",
            "match [n] | [] => 1 end",
        ),
        (
            "/of_nothing",
            "match p | none() => 1 end",
            "match p | some(k) => k end",
        ),
    ] {
        program.refused(&[(written, wrong)]).by_elaborator_in(
            at,
            |error| matches!(error, Error::MatrixUncovered { indices, .. } if indices.is_empty()),
        );
    }
}

// What a catch-all leaves is which cases a value is not at, and is read by no match: the arm of the case left out before it is still to be written, as the control writes it. An equation in scope says which case a value is at, and the arms of the others are left out; one that says nothing of the value leaves each to be written.
#[test]
fn a_case_a_catch_all_leaves_out_is_still_written_and_one_an_equation_rules_out_is_not() {
    let program = control(
        r#"
        use /std/{Nat, Option, Eq, print}

        induct Three: Type | red() | green() | blue(n: Nat) end

        def past(t: Three) -> Nat =>
            match t | red() => 0 | _ => match t | red() => 9 | green() => 1 | blue(n) => n end end;

        def fact(o: Option(Nat), _: Eq()(o, Option/some(3))) -> Nat =>
            match o | some(y) => y end;

        print(Nat/to_str(past(Three/blue(4)) + fact(Option/some(3), Eq/refl())))
        "#,
        b"7",
    );

    for (at, edit) in [
        ("/past", (" red() => 9 |", "")),
        ("/fact", ("_: Eq()(o, Option/some(3))", "_: Eq()(o, o)")),
    ] {
        program.refused(&[edit]).by_elaborator_in(
            at,
            |error| matches!(error, Error::MatrixUncovered { indices, .. } if indices.is_empty()),
        );
    }
}
