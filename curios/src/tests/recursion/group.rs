//! How a recursion is judged and computes in a type: a recursion and an applied call in a type, a family read as a relation, and what a judgment inside a recursion reads of its members — by value, withheld and in a slot.

use {crate::test_support::*, curios_common::fill};

/// A recursive definition computes in a type stated in another's body. `_held` leaves `Eq/refl`'s implicit to be solved, to a term that spells `halve` by value, and `_one_body` puts two definitions of one body to each other.
#[test]
fn a_recursive_definition_computes_in_a_type_a_body_states() {
    let source = r#"
        use /std/{Nat, Eq}
        def go(k : Nat) -> Nat => match k | 0 => 0 | p + 1 => go(p) + 2 end;
        def halve(k : Nat) -> Nat => match 0 < k | true => halve(k / 2) + 1 | false => 0 end;
        def again(k : Nat) -> Nat => match 0 < k | true => again(k / 2) + 1 | false => 0 end;
        def through(n : Nat) -> Nat =>
            let _closed : Eq()(go(3), 6) = Eq/refl();
            let _one_step : Eq()(go(n + 1), go(n) + 2) = Eq/refl();
            let _guarded : Eq()(halve(4), 3) = Eq/refl();
            let _held : Eq()(halve(n) + 1, 1 + halve(n)) = Eq/refl();
            let _one_body : Eq()(halve(n), again(n)) = Eq/refl();
            go(n);
        /std/print(Nat/to_str(through(3)))
        "#;

    assert_eq!(run(source), b"6");
}

/// A recursive definition whose result is a function computes when applied past its own parameters, written out and as the loop `Nat/descend` runs when its family is a function: `f(3)(1)` is the call `f(3)` applied to what is left, and a demand for its value unfolds that call rather than stopping at the outer application. A symbolic argument past the parameters rides along, so the last claim is a law rather than a sample.
#[test]
fn a_recursive_call_applied_past_its_parameters_computes_in_a_type() {
    let source = r#"
        use /std/{Nat, Eq, prove}
        def top(n : Nat) -> (Nat) -> Nat =>
            match n | 0 => (x) => x | p + 1 => (x) => top(p)(x) + 1 end;
        def measured(n : Nat, k : Nat) -> Nat =>
            Nat/descend(
                (x : Nat) => x,
                (_ : Nat) => (k : Nat) -> Nat,
                (x, ih) => (k) => match x | 0 => k | p + 1 => ih(p, prove())(k) + 1 end,
                n)(k);
        def _top : Eq()(top(3)(1), 4) = Eq/refl();
        def _measured : Eq()(measured(3, 10), 13) = Eq/refl();
        def _symbolic(k : Nat) -> Eq()(top(2)(k), k + 2) => Eq/refl();
        /std/print(Nat/to_str(measured(3, 10)))
        "#;

    assert_eq!(run(source), b"13");
}

/// `Eq(@Nat)` is the relation `(Nat, Nat) -> Prop` with no lambda around it: an indexed family at its parameters is a family of its own, so it stands where a relation is expected and reflexivity inhabits its diagonal. Both checkers see the partial application, since the certifier re-checks the program.
#[test]
fn an_indexed_family_at_its_parameters_is_a_relation() {
    let source = r#"
        use /std/{Nat, Eq}
        def diagonal(R: (Nat, Nat) -> Prop) -> Prop => (n: Nat) -> R(n, n);
        def _reflexive: diagonal(Eq(@Nat)) = (n) => Eq/refl();
        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// A recursion whose member is reached through a *dependent* index family.
//
// A member's name is defined to its slot while the group is being checked, so reduction turns a recursive reference into that slot and a committed solution can carry one. `RecItem::try_new` captures member *names* into the group's binder, so a slot reaching that point is not something the capture can bind. Both substitution walks spell a filled slot as its member's name, which is the capturable thing the group's binder is waiting for, and the elaborator materializes before it closes so the name lands where the capture still binds it; expanded to the member's body instead, the slot would meet the same solution in that body and the walk would never end — `recurse` answers a deepening walk by asking the allocator for stack, so the compilation would die by exhausting memory rather than refusing anything.
#[test]
fn a_rec_group_over_a_dependent_family_closes_without_expanding_its_own_members() {
    let source = r#"
        use /std/{Nat, Str, List}

        induct Shape: pub Type
        | leaf() | node(a: List(Shape))
        end

        induct Sizes: (Shape, Nat) -> pub Type
        | one(h: Nat): (Shape/leaf(), h)
        | many(@ps: List(Shape), @h: Nat, col: Column(ps, h)): (Shape/node(ps), h)
        | fitted(@s: Shape, @h0: Nat, h: Nat, inner: Sizes(s, h0)): (s, h)
        end
        induct Column: (List(Shape), Nat) -> pub Type
        | stop(): ([], 0)
        | part(
            @s: Shape,
            @rest: List(Shape),
            @h1: Nat,
            @h2: Nat,
            head: Sizes(s, h1),
            tail: Column(rest, h2),
          ): ([s, ..rest], h1 + h2)
        end

        def split(s: Shape, h: Nat) -> Sizes(s, h) =>
            match s
            | leaf() => Sizes/one(h)
            | node(ps) =>
                let made = split_column(ps, h);
                Sizes/fitted(h, Sizes/many(made.col))
            end;
        def split_column(ps: List(Shape), h: Nat) -> {th: Nat, col: Column(ps, th)} =>
            match ps
            | [] => (th = 0, col = Column/stop())
            | [child, ..rest] =>
                let below = split_column(rest, h);
                (th = h + below.th, col = Column/part(split(child, h), below.col))
            end;

        /std/print(Nat/to_str(split_column([Shape/leaf()], 7).th))
        "#;

    assert_eq!(run(source), b"7");
}

// A member not shown to end stands for nothing in its group's bodies, as the certifier checks them: no judgment inside a body reads a member withheld, its own body or a sibling's, written before it or after it. `f` calls itself at `0`, nothing below its argument, and `h` closes a cycle with `g` that does not descend, so each stands for nothing and its bound stays undischarged. The elaborator once opened a member's slot into the body it was filled with, an earlier sibling's at once and its own or a later one's on retry, and so filled each bound here — each refused by the certifier.
#[test]
fn no_judgment_inside_a_group_reads_a_member_withheld_from_it() {
    let bounded = |member: &str, groups: &str| {
        let error = error(&fill!(
            r#"
            use /std/{Nat, List}
            ${groups}
            /std/print("")
            "#,
            groups,
        ));
        assert!(
            error.contains(&fill!(
                "nothing discharged `/std/Bool/Holds(${member}(0) < List/length(@Nat, [1, 2, 3]))`",
                member,
            )) && !error.contains("certifier refusal"),
            "{error}"
        );
    };

    bounded(
        "f",
        "def f(n: Nat) -> Nat => match n | 0 => 0 | _ + 1 => List/get([1, 2, 3], f(0)) end;",
    );
    bounded(
        "h",
        "def g(n: Nat) -> Nat => match n | 0 => 0 | _ + 1 => List/get([1, 2, 3], h(0)) end;
        def h(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => g(k) end;",
    );
}

// A cycle has one answer, whichever member is written first: `g` and `h` call each other and do not descend, so `h`'s body reads `g(0)` as standing for nothing, though `g`'s own calls are all below its argument, and neither the bound nor the proposition stated over it holds. The control's `h` calls `g` nowhere, so `g` stands apart from it once each is declared alone.
#[test]
fn a_cycle_that_does_not_descend_is_read_by_value_in_neither_order() {
    let g = "g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => h(k) end";
    for (read, refusal) in [
        (
            "List/get([1, 2, 3], g(0))",
            "nothing discharged `Holds(g(0) < List/length(@Nat, [1, 2, 3]))`",
        ),
        ("need(g(0), True/qed())", "expected: `Holds(g(0) == 0)`"),
    ] {
        let h = fill!(
            "h(n: Nat) -> Nat => match n | 0 => 0 | _ + 1 => ${read} end",
            read
        );
        for (first, second) in [(g, h.as_str()), (h.as_str(), g)] {
            let error = error(&fill!(
                r#"
                use /std/{Nat, List}
                use /std/Bool/{True, Holds}
                def need(n: Nat, p: Holds(n == 0)) -> Nat => n;
                def ${first};
                def ${second};
                /std/print("")
                "#,
                first,
                second,
            ));
            assert!(
                error.contains(refusal) && !error.contains("certifier refusal"),
                "{error}"
            );
        }
    }
}

// A recursion's signatures are sorted with its members opaque, so the `T(2)` that `val`, which `T` calls, answers is read stuck, at the sort `Type`; its bodies are checked with the members shown to end unfolding, where `T(2)` reduces through `T`. The two readings cannot disagree on which sort `T(2)` is: `T`'s result sort holds every arm to `Type`, so an arm that is a proposition is refused where `T`'s body is checked, and no member's type folds to a `Prop` the opaque reading took for a `Type`. Refused by the elaborator, not the certifier.
#[test]
fn a_members_type_cannot_fold_to_a_proposition() {
    let error = error(
        r#"
        use /std/{Nat}
        use /std/Bool/{True, Holds}
        def T(n: Nat) -> Type => match n | 0 => Holds(true) | k + 1 => let _w = val(()); T(k) end;
        def val(u: {}) -> T(2) => True/qed();
        /std/print("")
        "#,
    );
    assert!(
        error.contains("inferred: `Prop`")
            && error.contains("expected: `Type`")
            && !error.contains("certifier refusal"),
        "{error}"
    );
}

// A recursive slot is the one solution the occurs check does not hold, and a signature reads a member through its slot, so a body reading a sibling at its signature, or an implicit solved from one, names a slot inside the solution that fills it. A walk through solutions stops at a filled slot, which stands for its member; walked into, such a program overflowed the elaborator's stack. In the first two programs `f` and `g` read each other through `id`, whose `@A` is solved from the sibling; in the third and the last the type itself needs the value it types. Solved, `val`'s body names `T` nowhere, so the two end and `val` is a function; written `@T(2)`, it calls `T`, which calls `val`, and nothing unfolds either.
#[test]
fn a_slot_reached_from_its_own_solution_is_judged() {
    let program = |members: &str, tail: &str| {
        fill!(
            r#"
            use /std/{Nat}
            def id(@A: Type, a: A) -> A => a;
            ${members}
            /std/print(Nat/to_str(${tail}))
            "#,
            members,
            tail,
        )
    };
    let refused = |members: &str, tail: &str, diagnostic: &str| {
        let error = error(&program(members, tail));
        assert!(
            error.contains(diagnostic) && !error.contains("certifier refusal"),
            "{error}"
        );
    };

    assert_eq!(
        run(&program(
            "def T(n: Nat) -> Type => match n | 0 => (Nat) -> Nat | k + 1 => T(k) end;
        def f(n: Nat) -> T(2) => match n | 0 => id((x) => x + 1) | k + 1 => id(g(k)) end;
        def g(n: Nat) -> T(2) => id(f(n));",
            "f(3)(3)",
        )),
        b"4"
    );
    refused(
        "def T(n: Nat) -> Type => match n | 0 => (Nat) -> Nat | k + 1 => T(k) end;
        def f(n: Nat) -> T(2) => match n | 0 => id((x) => x + 1) | k + 1 => id(g(k)) end;
        def g(n: Nat) -> T(2) => id(@T(2), n);",
        "f(3)(3)",
        "expected: `T(2)`",
    );
    assert_eq!(
        run(&program(
            "def T(n: Nat) -> Type => match n | 0 => (Nat) -> Nat | k + 1 => let _w = val; T(k) end;
        def val: T(2) = id((x) => x + 1);",
            "val(3)",
        )),
        b"4"
    );
    refused(
        "def T(n: Nat) -> Type => match n | 0 => (Nat) -> Nat | k + 1 => let _w = val; T(k) end;
        def val: T(2) = id(@T(2), (x) => x + 1);",
        "val(3)",
        "`T` is not shown to end, so nothing unfolds it",
    );
}

/// An implicit whose type a sibling computes is solved with what the sibling comes to, and not with a call of the sibling: `val`'s body names `T` nowhere, so the two end, and `T(0)` is `Nat` to what reads `val`. Solved with the call, `val` would call `T`, which calls `val` at a larger number, and nothing would unfold either.
#[test]
fn an_implicit_solved_from_a_siblings_type_calls_no_sibling() {
    let source = r#"
        use /std/{Nat, Bool, Option, print}
        def empty(@A: Type) -> Option(A) => Option/none();
        def T(n: Nat) -> Type =>
            match n
            | 0 => Nat
            | k + 1 => match val(k + 5) | none() => Bool | some(_) => Nat end
            end;
        def val(_n: Nat) -> Option(T(0)) => empty();
        def read: Option(Nat) = val(3);
        print(match read | none() => "none" | some(_) => "some" end)
        "#;

    assert_eq!(run(source), b"none");
}

/// Two members of one group that hand each other a constructor's fields convert where one unfolding of each meets the same two again. `first_in([T/node(kids), ..r])` and `first(T/node(kids))` unfold to `first(T/node(kids))` and `first_in(kids)`, the same two heads, and the first of those still takes its match apart, so the pair is unfolded again rather than apart; the closed pair, `first_in([T/node([])])` and `first(T/node([]))`, walks the same way to `0` on both sides. Both checkers read a pair met again by the same test.
#[test]
fn two_members_met_again_where_one_takes_a_constructor_apart_convert() {
    let program = |claim: &str| {
        fill!(
            r#"
            use /std/{Nat, List, Eq}
            induct T: Type | nil() | leaf(n: Nat) | node(kids: List(T)) end
            def first(t: T) -> Nat =>
                match t | nil() => 0 | leaf(n) => n | node(kids) => first_in(kids) end;
            def first_in(l: List(T)) -> Nat =>
                match l
                | [] => 0
                | [h, ..r] => match h | nil() => first_in(r) | leaf(_) => first(h) | node(_) => first(h) end
                end;
            ${claim}
            /std/print("")
            "#,
            claim
        )
    };

    assert_eq!(
        typecheck(&program(
            "def open(kids: List(T), r: List(T)) -> Eq()(first_in([T/node(kids), ..r]), first(T/node(kids))) => Eq/refl();"
        )),
        Ok(())
    );
    assert_eq!(
        typecheck(&program(
            "def closed() -> Eq()(first_in([T/node([])]), first(T/node([]))) => Eq/refl();"
        )),
        Ok(())
    );
}

/// Two recursions that conjoin one decision as often, one a step at a time and one two, are one at a number both take apart, where a function's call joins their conjuncts, the library's and a program's own alike: a pair met again past an arm of each is unfolded again. At two numbers, and at a variable, which neither takes apart, they stay two.
#[test]
fn two_recursions_of_two_strides_are_one_where_both_take_their_number_apart() {
    let program = |joined: fn(&str, &str) -> String, claim: &str| {
        let one = joined("q", "one(k, q)");
        let last = joined("q", "true");
        let two = joined("q", &format!("({})", joined("q", "two(j, q)")));
        fill!(
            r#"
            use /std/{Nat, Bool, Eq}
            pub def both(a: Bool, b: Bool) -> Bool => match a | true => b | false => false end;
            def one(n: Nat, q: Bool) -> Bool => match n | 0 => true | k + 1 => ${one} end;
            def two(n: Nat, q: Bool) -> Bool =>
                match n
                | 0 => true
                | k + 1 => match k | 0 => ${last} | j + 1 => ${two} end
                end;
            def same(n: Nat, q: Bool) -> Eq()(${claim}) => Eq/refl();
            /std/print("")
            "#,
            one,
            last,
            two,
            claim,
        )
    };

    for joined in [
        (|a, b| format!("Bool/and({a}, {b})")) as fn(&str, &str) -> String,
        |a, b| format!("both({a}, {b})"),
    ] {
        assert_eq!(typecheck(&program(joined, "one(4, q), two(4, q)")), Ok(()));
        for apart in ["one(4, q), two(3, q)", "one(n + 4, q), two(n + 4, q)"] {
            let report = typecheck(&program(joined, apart)).expect_err(apart);
            assert!(report.contains("type mismatch"), "{apart}: {report}");
        }
    }
}

/// A type that is a recursion's call held at a stuck `match` has the sort its arms have, asked where two applications at it are compared.
#[test]
fn a_type_that_calls_a_recursion_in_a_stuck_match_is_compared_at() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Eq, print}
        def R(j: Nat) -> Type => match j | 0 => Nat | s + 1 => R(s) end;
        def T(n: Nat) -> Type => match n | 0 => Nat | _ => R(n) end;
        def id(@A: Type, a: A) -> A => a;
        def _same(n: Nat, f: (T(n)) -> T(n), x: T(n)) -> Eq()(f(id(x)), f(x)) => Eq/refl();
        print("ok")
        "#),
        b"ok"
    );
}

/// A recursive type named as a lambda's domain is the type written there, whether the lambda is settled against a hole or inferred, and the recursion is what is refused: the domain is passed over with its lambda, and the type elaboration writes beside the lambda, as `pick`'s argument or `_f`'s annotation, names `T` outside one.
#[test]
fn a_recursive_type_named_as_a_lambdas_domain_is_refused_as_the_recursion_it_is() {
    for body in ["pick((x: T) => x)", "let _f = (x: T) => x; Nat"] {
        let report = error(&fill!(
            r#"
            use /std/{Nat}
            def pick(@A: Type, _a: A) -> Type => Nat;
            def T: Type = ${body};
            /std/print("unreachable")
            "#,
            body
        ));

        assert!(report.contains("evaluation cycle"), "{report}");
        assert!(report.contains("`T` evaluates itself"), "{report}");
    }
}

/// A call of a sibling that only elaboration writes, in an implicit it solves or in the type a `let` keeps, does not keep a group from ending: spelled by what it comes to, it is no call. `T` names `val`, and `val`'s text names `T` nowhere, so the two end, and `T(0)` is `Nat` to what reads `val`.
#[test]
fn a_call_only_elaboration_writes_does_not_keep_a_group_from_ending() {
    for (answer, taken) in [
        ("Option(T(0))", "let _w = val(k + 5); Bool"),
        ("Option(Option(T(0)))", "let _w = val(k + 5); Bool"),
        (
            "Option(Option(T(0)))",
            "match val(k + 5) | none() => Bool | some(_) => Nat end",
        ),
    ] {
        let read = answer.replace("T(0)", "Nat");
        let source = fill!(
            r#"
            use /std/{Nat, Bool, Option, print}
            def empty(@A: Type) -> Option(A) => Option/none();
            def T(n: Nat) -> Type => match n | 0 => Nat | k + 1 => ${taken} end;
            def val(_n: Nat) -> ${answer} => empty();
            def read: ${read} = val(3);
            print(match read | none() => "none" | some(_) => "some" end)
            "#,
            taken,
            answer,
            read
        );

        assert_eq!(run(&source), b"none", "{answer}, {taken}");
    }
}

/// Nor does one that a type names once the group's members hold their bodies: `empty()` waits for what `Row(0)` comes to, and its hidden argument is then solved with `T(0)` by the member's name. The same call written by the text is one, and the group is not shown to end.
#[test]
fn a_call_a_type_filled_in_late_holds_does_not_keep_a_group_from_ending() {
    let source = |second: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Option, print}
            def empty(@A: Type) -> Option(A) => Option/none();
            def T(n: Nat) -> Type => match n | 0 => Nat | k + 1 => let _w = val(k + 5); Bool end;
            def Row(n: Nat) -> Type => match n | 0 => {Nat, Option(Option(T(0)))} | _ + 1 => Nat end;
            def val(_n: Nat) -> Row(0) => (0, ${second});
            def read: {Nat, Option(Option(Nat))} = val(3);
            print(match read.1 | none() => "none" | some(_) => "some" end)
            "#,
            second
        )
    };
    assert_eq!(run(&source("empty()")), b"none");

    let refused = error(&source("empty(@Option(T(0)))"));
    assert!(refused.starts_with("type mismatch"), "{refused}");
}
