//! A sort its declaration leaves to each caller: what one written `Sort` closes as, what a use states, and where the word is refused.

use {super::test_support::*, crate::test_support::*, curios_common::fill};

// One definition serves a number and a proof: each use states the sort it stands at, and the proof handed to it weighs nothing the number's use reads.
#[test]
fn one_definition_serves_a_number_and_a_proof() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}
        def keep(@A: Sort, a: A) -> A => a;
        def proof: True = keep(True/qed());
        /std/print(Nat/to_str(keep(41) + 1))
        "#;

    assert_eq!(run(source), b"42");
}

// Each written `Sort` is a parameter of its declaration, as each written `Type` is a level of its own; a declaration that writes none leaves none.
#[test]
fn each_written_sort_is_a_parameter_of_its_declaration() {
    let source = r#"
        use /std/{Nat}
        def none(@A: Type, a: A) -> A => a;
        def one(@A: Sort, a: A) -> A => a;
        def two(@A: Sort, @B: Sort, a: A, b: B) -> A => a;
        /std/print("")
        "#;
    let sorts = sort_parameters(source);

    assert_eq!(sorts["/none"], 0, "{sorts:?}");
    assert_eq!(sorts["/one"], 1, "{sorts:?}");
    assert_eq!(sorts["/two"], 2, "{sorts:?}");
}

// Two written sorts the declaration requires equal are one parameter: an equation relates two types of one sort, so `A` and `B` stand at one.
#[test]
fn two_written_sorts_a_declaration_identifies_are_one_parameter() {
    let source = r#"
        use /std/{Nat, Eq}
        def cast(@A: Sort, @B: Sort, e: Eq()(A, B), a: A) -> B => match e | refl() => a end;
        /std/print(Nat/to_str(cast(Eq/refl(), 5)))
        "#;

    assert_eq!(sort_parameters(source)["/cast"], 1);
    assert_eq!(run(source), b"5");
}

// A family over a sort holds a number at one instance and a proof at another, an inductive and a structure alike.
#[test]
fn a_family_over_a_sort_holds_a_number_and_a_proof() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}
        induct Maybe(A: Sort): pub Type
        | some(A)
        | none()
        end
        struct Kept(A: Sort): pub Type { value: A }
        def found: Maybe(True) = Maybe/some(True/qed());
        def count(m: Maybe(True)) -> Nat => match m | some(_) => 1 | none() => 0 end;
        def number: Kept(Nat) = Kept { value = 41 };
        def proof: Kept(True) = Kept { value = True/qed() };
        /std/print(Nat/to_str(number.value + count(found)))
        "#;

    assert_eq!(run(source), b"42");
}

// A predicate into a sort its caller states is one transport for data and for proofs, and one induction on a measure for both: the definitions `/std` writes twice.
#[test]
fn a_predicate_into_a_sort_serves_data_and_proofs() {
    let source = r#"
        use /std/{Nat, Eq, prove}
        use /std/Bool/{True, False, Holds}
        def carry(@A: Type, @x: A, @y: A, P: (A) -> Sort, p: Eq()(x, y), v: P(x)) -> P(y) =>
            match p | refl() => v end;
        def none_below(m: Nat, k: Nat, below: Holds(m < k), within: Holds(k <= 0)) -> False =>
            prove();
        def descend_within(@S: Type, measure: (S) -> Nat, P: (S) -> Sort, step: (s: S, ih: (t: S, r: Holds(measure(t) < measure(s))) -> P(t)) -> P(s), k: Nat, s: S, within: Holds(measure(s) <= k)) -> P(s) =>
            match k
            | 0 => step(s, (t, r) => match none_below(measure(t), measure(s), r, within) end)
            | kp + 1 => step(s, (t, r) => descend_within(measure, P, step, kp, t, prove()))
            end;
        def down(
            @S: Type,
            measure: (S) -> Nat,
            P: (S) -> Sort,
            step: (s: S, ih: (t: S, r: Holds(measure(t) < measure(s))) -> P(t)) -> P(s),
            s: S,
        ) -> P(s) =>
            descend_within(measure, P, step, measure(s), s, Nat/le/refl(measure(s)));
        def three: Eq()(3, 3) = Eq/refl();
        def data: Nat = carry((n: Nat) => Nat, three, 38);
        def proof: Holds(Nat/eql(3, 3)) =
            carry((n: Nat) => Holds(Nat/eql(n, 3)), three, True/qed());
        def total: Nat = down((n: Nat) => n, (n: Nat) => Nat, (s, ih) => s, 4);
        def holds: True = down((n: Nat) => n, (n: Nat) => True, (s, ih) => True/qed(), 4);
        /std/print(Nat/to_str(data + total))
        "#;

    assert_eq!(run(source), b"42");
}

// A definition that calls itself leaves a sort to its caller as any other does.
#[test]
fn a_recursive_definition_leaves_a_sort_to_its_caller() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}
        def after(@A: Sort, n: Nat, a: A) -> A =>
            match n
            | 0 => a
            | m + 1 => after(m, a)
            end;
        def proof: True = after(3, True/qed());
        /std/print(Nat/to_str(after(3, 42)))
        "#;

    assert_eq!(run(source), b"42");
}

// Two calls of declarations over one family each state their own sort, one nested in the other: mapping an option of a proof to an option of a number and reading it, and the other way about. Each occurrence of the family is read at the sort its own call states.
#[test]
fn a_call_at_one_sort_nests_in_a_call_at_the_other() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}
        induct Maybe(A: Sort): pub Type
        | some(A)
        | none()
        end
        def map(@A: Sort, @B: Sort, m: Maybe(A), f: (A) -> B) -> Maybe(B) =>
            match m | some(a) => Maybe/some(f(a)) | none() => Maybe/none() end;
        def or(@A: Sort, m: Maybe(A), default: A) -> A =>
            match m | some(a) => a | none() => default end;
        def count(found: Maybe(True)) -> Nat => or(map(found, (p) => 41), 0);
        def proof(found: Maybe(Nat)) -> True => or(map(found, (n) => True/qed()), True/qed());
        def held: True = proof(Maybe/some(1));
        /std/print(Nat/to_str(count(Maybe/some(True/qed())) + 1))
        "#;

    assert_eq!(run(source), b"42");
}

// A `Sort` the declaration's own terms decide is no caller's to state: refused where it is written, which is the word to change, with the sort it can only be, beside the term that decided it. That is the term its author wrote, where what decides is the type a hidden argument is read off: the type stands at the binder it was written at, with which nothing is wrong.
#[test]
fn a_sort_its_declaration_decides_is_refused_with_what_it_is() {
    for (declaration, decider, sort) in [
        ("def f(A: Sort) -> Type => A;", "A;", "Type"),
        ("def f(@A: Sort, x: A) -> Nat => takes(x);", "x);", "Type"),
        (
            "def f(k: (@D: Sort, d: D) -> Nat, P: Prop, p: P) -> Nat => k(p);",
            "p);",
            "Prop",
        ),
    ] {
        let report = error(&fill!(
            "use /std/{Nat} def takes(@T: Type, _x: T) -> Nat => 0;\n${declaration}\n/std/print(\"\")\n",
            declaration
        ));
        let column = |text: &str| declaration.rfind(text).expect("the text is written") + 1;
        for said in [
            format!("sort decided\n│  this `Sort` can only be `{sort}`\n"),
            format!(
                "├─ this term decides it as `{sort}`; 2:{}\n",
                column(decider)
            ),
            format!("└─ [error] 2:{}", column("Sort")),
        ] {
            assert!(report.contains(&said), "{declaration}: {report}");
        }
    }

    // A proposition with two constructors is matched into a proposition alone, so the match decides the sort its result stands at.
    let a_proposition = error(
        r#"
        induct Two: pub Prop
        | a()
        | b()
        end
        def pick(@A: Sort, t: Two, x: A, y: A) -> A => match t | a() => x | b() => y end;
        /std/print("")
        "#,
    );
    assert!(
        a_proposition.contains("this `Sort` can only be `Prop`"),
        "{a_proposition}"
    );
}

// Two terms that decide one `Sort` apart are told so: the second where the report stands, as the sort it needs, and the first as the sort it decided, where a mismatch or an elimination's refusal would state a sort the declaration never wrote. Put to each rule that reads a sort: two sorts compared, an implicit argument's sort, and the guard on a proposition matched into data.
#[test]
fn a_sort_two_terms_decide_apart_is_refused_as_decided_twice() {
    for (rule, declaration, here, there) in [
        (
            "two arms of a match",
            "pub def F(c: Bool) -> Sort => match c | true => Two | false => Nat end;",
            "Prop",
            "Type",
        ),
        (
            "two explicit arguments",
            "pub def both(A: Sort) -> Nat => at_type(A) + at_prop(A);",
            "Prop",
            "Type",
        ),
        (
            "two implicit arguments",
            "pub def both(@A: Sort, x: A) -> Nat => takes(x) + proves(x);",
            "Prop",
            "Type",
        ),
        (
            "a use at a type, then a match on a proposition",
            "pub def pick(@A: Sort, t: Two, x: A, y: A) -> A => after(takes(x), match t | a() => x | b() => y end);",
            "Prop",
            "Type",
        ),
        (
            "a match on a proposition, then a use at a type",
            "pub def pick(@A: Sort, t: Two, x: A, y: A) -> Nat => let z: A = match t | a() => x | b() => y end; takes(z);",
            "Type",
            "Prop",
        ),
    ] {
        let report = error(&fill!(
            r#"
            use /std/{Nat, Bool}
            induct Two: pub Prop
            | a()
            | b()
            end
            def at_type(B: Type) -> Nat => 0;
            def at_prop(P: Prop) -> Nat => 0;
            def takes(@B: Type, b: B) -> Nat => 0;
            def proves(@P: Prop, p: P) -> Nat => 0;
            def after(@B: Sort, n: Nat, b: B) -> B => b;
            ${declaration}
            /std/print("")
            "#,
            declaration
        ));

        assert!(
            report.contains(&format!("this term decides it as `{here}`"))
                && report.contains(&format!("decides it as `{there}`")),
            "{rule}: {report}"
        );
    }

    // The first term is shown as the report's second place, wherever its check was recorded as the decision: the `A` handed to `at_type`, under the one handed to `at_prop`.
    let report = error(
        r#"
        use /std/{Nat, Bool}
        def at_type(B: Type) -> Nat => 0;
        def at_prop(P: Prop) -> Nat => 0;
        pub def both(A: Sort) -> Nat => at_type(A) + at_prop(A);
        /std/print("")
        "#,
    );
    // The further place stands first, closed by what stands there, and the report's own after it.
    let (noted, refused) = report
        .split_once("├─ this term decides it as `Type`")
        .unwrap_or_else(|| panic!("the first term is not noted: {report}"));
    let column = |rendered: &str| {
        rendered
            .lines()
            .filter_map(|line| line.find('^'))
            .next_back()
            .unwrap_or_else(|| panic!("no caret: {rendered}"))
    };
    assert!(column(noted) < column(refused), "{report}");

    // A term that hands its type to a hidden argument is noted where it is written too, and not where its type is.
    let declaration = "def both(@A: Sort, x: A) -> Nat => takes(x) + proves(x);";
    let report = error(&fill!(
        "use /std/{Nat} def takes(@T: Type, _x: T) -> Nat => 0; def proves(@P: Prop, _p: P) -> Nat => 0;\n${declaration}\n/std/print(\"\")\n",
        declaration
    ));
    let first = declaration.find("x) +").expect("the first term is written") + 1;
    assert!(
        report.contains(&format!("├─ this term decides it as `Type`; 2:{first}\n")),
        "{report}"
    );
}

// The word stands where a caller reads it: a body, a local definition, a concept and a witness each hold one sort, and a family's own sort is `Type` or `Prop`.
#[test]
fn a_sort_is_written_where_a_caller_states_it() {
    for (site, source) in [
        (
            "a body",
            r#"
            use /std/{Nat}
            def g: Nat = ((A: Sort) => 1)(Nat);
            /std/print("")
            "#,
        ),
        (
            "a local definition",
            r#"
            use /std/{Nat}
            def f(n: Nat) -> Nat =>
                let id(@A: Sort, a: A) -> A => a;
                id(n);
            /std/print("")
            "#,
        ),
        (
            "a concept",
            r#"
            use /std/{Str}
            concept Named(A: Sort): pub Type {
                name(A) -> Str,
            }
            /std/print("")
            "#,
        ),
        (
            "a witness",
            r#"
            use /std/{Str, Show}
            induct Wrap(A: Type): pub Type
            | wrap(A)
            end
            satisfy Show(Wrap(Sort)) {
                show = (w) => "wrap",
            }
            /std/print("")
            "#,
        ),
    ] {
        let report = error(source);
        assert!(
            report.contains("a caller chooses it")
                && report.contains(&format!("`Sort` stands in {site}")),
            "{site}: {report}"
        );
    }

    let own_sort = error(
        r#"
        induct Open(A: Type): pub Sort
        | mk(A)
        end
        /std/print("")
        "#,
    );
    assert!(
        own_sort.contains("expected: the keyword `Prop`"),
        "{own_sort}"
    );
}

// A tuple type over two sorts each left to a caller is a proposition where both are stated `Prop` and a type otherwise: no one sort is its own, and it is refused where it is written.
#[test]
fn a_tuple_type_over_two_sorts_left_to_a_caller_is_refused() {
    let report = error(
        r#"
        def both(@A: Sort, @B: Sort, a: A, b: B) -> {A, B} => (a, b);
        /std/print("")
        "#,
    );
    assert!(
        report.contains("this tuple type stands over two sorts each left to a caller"),
        "{report}"
    );

    // Over one sort left to a caller and a type, the tuple is a type whatever the caller states.
    let one_sort = r#"
        use /std/{Nat}
        def beside(@A: Sort, a: A, n: Nat) -> {A, Nat} => (a, n);
        /std/print(Nat/to_str(beside(1, 41).1 + 1))
        "#;
    assert_eq!(run(one_sort), b"42");
}

// A value at a sort left to a caller is a proof at one use, so the declaration is checked with it neither: two such values are not one, as two proofs would be, and a recursion answering one is asked for a value of it as any is.
#[test]
fn a_value_at_a_sort_left_to_a_caller_is_known_neither_proof_nor_data() {
    let not_irrelevant = error(
        r#"
        use /std/{Eq}
        def same(@A: Sort, a: A, b: A) -> Eq()(a, b) => Eq/refl();
        /std/print("")
        "#,
    );
    assert!(not_irrelevant.contains("type mismatch"), "{not_irrelevant}");

    let partial = error(
        r#"
        use /std/{Nat}
        def spin(@A: Sort, n: Nat) -> A => spin(n);
        /std/print("")
        "#,
    );
    assert!(
        partial.contains("no value was found of the type it answers: `A`"),
        "{partial}"
    );
}

// A declaration is checked once at every way of stating the sorts it leaves, so it leaves a bounded number.
#[test]
fn a_declaration_leaves_a_bounded_number_of_sorts() {
    let nine = r#"
        def nine(
            @A: Sort, @B: Sort, @C: Sort, @D: Sort, @E: Sort, @F: Sort, @G: Sort, @H: Sort, @I: Sort,
            a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I,
        ) -> A => a;
        /std/print("")
        "#;
    let report = error(nine);
    assert!(report.contains("leaves 9 sorts to its caller"), "{report}");

    let eight = r#"
        def eight(
            @A: Sort, @B: Sort, @C: Sort, @D: Sort, @E: Sort, @F: Sort, @G: Sort, @H: Sort,
            a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H,
        ) -> A => a;
        /std/print("")
        "#;
    assert_eq!(typecheck(eight), Ok(()));
}

// The library holds a proof where it holds data: a list and an option of proofs, an equation between two of them, and a box of one, each the declaration that holds data at another sort.
#[test]
fn the_library_holds_proofs_where_it_holds_data() {
    let source = r#"
        use /std/{Nat, List, Option, Eq, Box}
        use /std/Bool/{True}
        def proofs: List(True) = [True/qed(), True/qed()];
        def found: Option(True) = Option/some(True/qed());
        def same: Eq()(True/qed(), True/qed()) = Eq/refl();
        def entry() -> /std/Io({}) =>
            let _held = Box/new(True/qed())!;
            let count = match found | some(_) => 1 | none() => 0 end;
            /std/print(Nat/to_str(List/length(proofs) + count));
        entry()
        "#;

    assert_eq!(run(source), b"3");
}

// A pair of two values whose sorts are both left to inference is what they come to: `no` is handed two proofs, so their pair is a proof, and `Eq` relates it to itself. Handed to a parameter that takes a type, the pair is refused where the second proof makes it a proposition, and is taken where one of the two is a number.
#[test]
fn a_pair_of_two_open_sorts_is_what_they_come_to() {
    let source = |bound: &str, handed: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            def kept(@A: Type, _a: A) -> Nat => 0;
            def f(P: Prop, Q: Prop, p: P, q: Q) -> Nat => let no = ${bound}; no(${handed});
            /std/print("ok")
            "#,
            bound,
            handed
        )
    };

    let linked = "(x, y, z, link: Eq()(z, (x, y))) => 0";
    assert_eq!(run(&source(linked, "p, q, (p, q), Eq/refl()")), b"ok");

    let kept = "(x, y) => kept((x, y))";
    assert_eq!(run(&source(kept, "1, q")), b"ok");
    let report = error(&source(kept, "p, q"));
    assert!(
        report.starts_with("sort mismatch") && !report.contains("bug of the compiler"),
        "{report}"
    );
}

// A pair handed on through a name is looked at by nobody again once its sorts are known, so it is told where the item closes; and a `Sort` the declaration wrote beside a proposition is what makes their pair a type, which no caller could state otherwise.
#[test]
fn a_pair_held_to_a_type_is_told_wherever_its_sorts_become_known() {
    let source = |binders: &str, body: &str| {
        fill!(
            r#"
            use /std/{Nat}
            def kept(@A: Type, _a: A) -> Nat => 0;
            def f(${binders}) -> Nat => ${body};
            /std/print("ok")
            "#,
            binders,
            body
        )
    };

    let proofs = "P: Prop, Q: Prop, p: P, q: Q";
    let named = "let no = (x, y) => let t = (x, y); kept(t); no";
    let report = error(&source(proofs, &format!("{named}(p, q)")));
    assert!(
        report.starts_with("sort mismatch")
            && report.contains("each of its fields came to a proposition"),
        "{report}"
    );
    assert_eq!(run(&source(proofs, &format!("{named}(1, q)"))), b"ok");

    // With a name between or without, the author is told one thing: the `Sort` that can only be `Type`, where it is written, beside the pair that decides it, as they wrote it.
    let binders = "@A: Sort, Q: Prop, a: A, q: Q";
    let named = "let no = (x, y) => kept((x, y)); no(a, q)";
    for (held, pair) in [
        ("kept((a, q))", "(a, q)"),
        (named, "(x, y)"),
        ("let no = (y, x) => kept((x, y)); no(q, a)", "(x, y)"),
    ] {
        let report = error(&source(binders, &format!("\n{held}")));
        let column = held.rfind(pair).expect("the pair is written") + 1;
        assert!(
            report.starts_with("sort decided\n│  this `Sort` can only be `Type`\n")
                && report.contains(&format!("├─ this term decides it as `Type`; 5:{column}\n"))
                && report.ends_with("└─ [error] 4:23"),
            "{held}: {report}"
        );
    }
    assert_eq!(run(&source("@A: Type, Q: Prop, a: A, q: Q", named)), b"ok");
}

// A pair no text writes the type of stands over two sorts left to a caller as one written does: handed to a parameter that states a sort of its own, or a type, it is refused by its own report, a pair inside a pair counted by its leaves. One nothing holds to a sort may be either, and is taken.
#[test]
fn a_pair_only_read_over_two_sorts_is_refused_where_it_is_held_to_one() {
    let source = |body: &str| {
        fill!(
            r#"
            use /std/{Nat}
            def kept(@A: Type, _a: A) -> Nat => 0;
            def f(@A: Sort, @B: Sort, @C: Sort, a: A, b: B, c: C, k: (@D: Sort, d: D) -> Nat) -> Nat => ${body};
            /std/print("ok")
            "#,
            body
        )
    };

    for held in ["k((a, b))", "kept((a, b))", "kept(((a, b), c))"] {
        let report = error(&source(held));
        assert!(report.starts_with("ambiguous sort"), "{held}: {report}");
    }
    for taken in ["k(a)", "kept((a, 1))", "let p = (a, b); k(a)"] {
        assert_eq!(run(&source(taken)), b"ok", "{taken}");
    }
}
