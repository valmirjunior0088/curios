//! A field that names a member of its group stores it: the field holds the member's parts, as it would written out by eta, and answering the record calls the member's leading lambdas alone.
//!
//! The rule is the totality decision's, *A call is read off a path* (`documentation/design/soundness/totality-of-the-erased-program.md`). Each control's `Small` reaches the group from a proof, which both checkers refuse of a group that does not descend, and its `read`, where it has one, unfolds the group in a type, which neither does of one. A refusal leaves `read` out, so it is refused for its recursion alone.

use {super::test_support::*, curios_common::fill};

/// `source`'s group is accepted by both checkers, and each of `loops`, an edit of it with `read` left out, is a recursion that does not descend, which both refuse where `Small` reaches it.
fn stores(source: &str, read: &str, loops: &[(&str, &str)]) {
    let accepted = control(source, b"ok");
    for edit in loops {
        accepted
            .refused(&[*edit, (read, "")])
            .by_elaborator_in("/Small", |error| {
                matches!(error, curios_elab::Error::PartialInErasedPosition { .. })
            })
            .by_certifier_in("/Small", |error| {
                matches!(error, curios_cert::Error::NotTotal { .. })
            });
    }
}

/// `less`, read off `order`, whose field `less` is `stored`.
fn pair(stored: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool, Eq};

        struct Less: Type { lt: (Nat) -> Bool }

        struct Order: Type { less: Less, ord: (Nat) -> Nat }

        let coded(b: Bool) -> Nat => match b | true => 0 | false => 1 end;

        let apply(l: Less, n: Nat) -> Bool => l.lt(n);

        let run(o: Order, n: Nat) -> Bool => o.less.lt(n);

        let hand_on(o: Order, n: Nat) -> Bool => apply(o.less, n);

        let less: Less = Less { lt = (n) => order.ord(n) == 0 }
        and order: Order = Order { less = ${stored}, ord = (n) => n };

        let read(n: Nat) -> Eq()(less.lt(n), order.ord(n) == 0) => Eq/refl();

        let Small(n: Nat) -> /std/Bool/True =>
            match less.lt(n) | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

        /std/print("ok")
        "#,
        stored,
    )
}

/// The equation [`pair`] states of its group.
const READ: &str = "let read(n: Nat) -> Eq()(less.lt(n), order.ord(n) == 0) => Eq/refl();";

// Naming a member at a field calls nothing of it but its leading lambdas, so a record and the member read off it are no loop, whether the field names the member or writes it out by eta. Each refusal has `less.lt` reach itself through `order`: the field applied, the field named and handed on, bound by a `let`, read off a binder `order` is applied to, `order` handed to a function that applies the field or hands it on, and `order`'s other field running what `order` stores.
//
// Mutation-checked: with the parts a field makes calling nothing, the refusals through the field are admitted.
#[test]
fn a_field_that_stores_a_member_is_the_member_where_it_is_read() {
    let lt = |body: &'static str| ("lt = (n) => order.ord(n) == 0", body);
    let loops = [
        lt("lt = (n) => order.less.lt(n)"),
        lt("lt = (n) => apply(order.less, n)"),
        lt("lt = (n) => let l = order.less; l.lt(n)"),
        lt("lt = (n) => ((o: Order) => o.less.lt(n))(order)"),
        lt("lt = (n) => run(order, n)"),
        lt("lt = (n) => hand_on(order, n)"),
        ("ord = (n) => n }", "ord = (n) => coded(less.lt(n)) }"),
    ];
    for stored in ["less", "Less { lt = (n) => less.lt(n) }"] {
        stores(&pair(stored), READ, &loops);
    }
}

// What a field stores is read through a record that stores its holder, and through a function that answers the holder: `key` stores `order`, which stores `less`, so a part `key`'s record makes is one `order`'s made. The refusals have `less.lt` reach itself down the two fields, down them through a function `key.order` is handed to, and off the record `get` answers.
#[test]
fn a_stored_member_is_read_through_each_record_that_holds_it() {
    stores(
        r#"
        use /std/{Nat, Bool, Eq};

        struct Less: Type { lt: (Nat) -> Bool }

        struct Order: Type { less: Less, ord: (Nat) -> Nat }

        struct Key: Type { order: Order, tag: Nat }

        let run(o: Order, n: Nat) -> Bool => o.less.lt(n);

        let less: Less = Less { lt = (n) => key.order.ord(n) == get(n).ord(0) }
        and order: Order = Order { less = less, ord = (n) => n }
        and get(_: Nat) -> Order => Order { less = Less { lt = (n) => less.lt(n) }, ord = (n) => n }
        and key: Key = Key { order = order, tag = 0 };

        let read(n: Nat) -> Eq()(less.lt(n), n == 0) => Eq/refl();

        let Small(n: Nat) -> /std/Bool/True =>
            match less.lt(n) | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

        /std/print("ok")
        "#,
        "let read(n: Nat) -> Eq()(less.lt(n), n == 0) => Eq/refl();",
        &[
            (
                "key.order.ord(n) == get(n).ord(0)",
                "key.order.less.lt(n) && get(n).ord(0) == 0",
            ),
            (
                "key.order.ord(n) == get(n).ord(0)",
                "run(key.order, n) && get(n).ord(0) == 0",
            ),
            (
                "key.order.ord(n) == get(n).ord(0)",
                "get(n).less.lt(n) && key.order.ord(n) == 0",
            ),
        ],
    );
}

// A field may apply the member it names to its holder's parameters, which the parts it makes hand on: `order(k)` stores `less(k)`, so `order(k).less.lt(n)` is `less(k).lt(n)`. A recursion that descends on what the field hands the member is one that descends on it, and the refusals have `less(k).lt` reach itself at `k` and `n`, or at a `k` no smaller.
#[test]
fn a_member_stored_applied_is_handed_its_holders_parameters() {
    stores(
        r#"
        use /std/{Nat, Bool, Eq};

        struct Less: Type { lt: (Nat) -> Bool }

        struct Order: Type { less: Less, ord: (Nat) -> Nat }

        let less(k: Nat) -> Less =>
            Less { lt = (n) => match k | 0 => order(k).ord(n) == 0 | j + 1 => order(j).less.lt(n) end }
        and order(k: Nat) -> Order => Order { less = less(k), ord = (n) => n };

        let read(n: Nat) -> Eq()(less(2).lt(n), n == 0) => Eq/refl();

        let Small(n: Nat) -> /std/Bool/True =>
            match less(n).lt(n) | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

        /std/print("ok")
        "#,
        "let read(n: Nat) -> Eq()(less(2).lt(n), n == 0) => Eq/refl();",
        &[
            ("order(j).less.lt(n)", "order(k).less.lt(n)"),
            ("order(j).less.lt(n)", "order(j + 1).less.lt(n)"),
            ("less = less(k),", "less = less(k + 1),"),
        ],
    );
}

// Answering a record answers what it stores, so the leading lambdas of a stored member are called there: `holder(k)` stores `fun(k)`, and each is answered once the other's field lambdas alone read it. The refusal has `fun(k)` read `holder(k)` as it is answered, where no field lambda runs, and no function calls itself: answering either answers the other, for ever.
//
// Mutation-checked: with answering a holder's record calling nothing of what it stores, the refusal is admitted.
#[test]
fn answering_a_record_calls_the_leading_lambdas_of_what_it_stores() {
    stores(
        r#"
        use /std/{Nat, Eq};

        struct Fun: Type { go: (Nat) -> Nat, size: Nat }

        struct Holder: Type { fun: Fun, tag: Nat }

        let fun(k: Nat) -> Fun => Fun { go = (n) => holder(k).tag + n, size = k + 1 }
        and holder(k: Nat) -> Holder => Holder { fun = fun(k), tag = k };

        let read(k: Nat) -> Eq()(holder(k).fun.size, k + 1) => Eq/refl();

        let Small(k: Nat) -> /std/Bool/True =>
            match fun(k).size == 0 | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

        /std/print("ok")
        "#,
        "let read(k: Nat) -> Eq()(holder(k).fun.size, k + 1) => Eq/refl();",
        &[("size = k + 1 }", "size = holder(k).tag + 1 }")],
    );
}

// Fields that name each other's members in a circle store nothing and are terms their records run: each calls the leading lambdas it names, so the circle is a recursion of those, which must descend on its own. The control's `size` names no member. The refusal's names a field of `holder`, whose own field names `fun`, so answering either answers the other.
//
// Mutation-checked: with the fields of a circle read as nothing, the refusal is admitted.
#[test]
fn fields_that_name_each_others_members_are_terms_their_records_run() {
    stores(
        r#"
        use /std/{Nat, Eq};

        struct Fun: Type { go: (Nat) -> Nat, size: Nat }

        struct Holder: Type { fun: Fun, tag: Nat }

        let fun(k: Nat) -> Fun => Fun { go = (n) => holder(k).tag + n, size = k }
        and holder(k: Nat) -> Holder => Holder { fun = fun(k), tag = k };

        let read(k: Nat) -> Eq()(holder(k).fun.size, k) => Eq/refl();

        let Small(k: Nat) -> /std/Bool/True =>
            match fun(k).size == 0 | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

        /std/print("ok")
        "#,
        "let read(k: Nat) -> Eq()(holder(k).fun.size, k) => Eq/refl();",
        &[("size = k }", "size = holder(k).tag }")],
    );
}

// A field may name a field of a member, which stores the parts under it: `less.lt` is `order.base`, a field lambda, and `key.less` the record `order` holds at `less`. The refusals have each name what reaches itself back.
#[test]
fn a_field_of_a_member_is_stored_as_the_parts_under_it() {
    stores(
        r#"
        use /std/{Nat, Bool, Eq};

        struct Less: Type { lt: (Nat) -> Bool }

        struct Order: Type { less: Less, base: (Nat) -> Bool }

        struct Key: Type { less: Less, tag: Nat }

        let less: Less = Less { lt = order.base }
        and order: Order = Order { less = Less { lt = (n) => less.lt(n) }, base = (n) => n == 0 };

        let key: Key = Key { less = held.less, tag = 0 }
        and held: Order = Order { less = Less { lt = (n) => key.tag == n }, base = (n) => n == 0 };

        let read(n: Nat) -> Eq()(less.lt(n), n == 0) => Eq/refl();

        let Small(n: Nat) -> /std/Bool/True =>
            match less.lt(n) && key.less.lt(n)
            | true => /std/Bool/True/qed()
            | false => /std/Bool/True/qed()
            end;

        /std/print("ok")
        "#,
        "let read(n: Nat) -> Eq()(less.lt(n), n == 0) => Eq/refl();",
        &[
            ("lt = order.base }", "lt = order.less.lt }"),
            ("key.tag == n }", "key.less.lt(n) }"),
        ],
    );
}

/// `big`, a record of `fields` field lambdas read off `order`, which stores it.
fn wide(fields: usize) -> String {
    let declared = (0..fields)
        .map(|field| format!("f{field}: (Nat) -> Nat"))
        .collect::<Vec<_>>()
        .join(", ");
    let written = (0..fields)
        .map(|field| format!("f{field} = (n) => order.ord(n)"))
        .collect::<Vec<_>>()
        .join(", ");
    fill!(
        r#"
        use /std/{Nat};

        struct Big: Type { ${declared} }

        struct Order: Type { big: Big, ord: (Nat) -> Nat }

        let big: Big = Big { ${written} }
        and order: Order = Order { big = big, ord = (n) => n };

        let Small(n: Nat) -> /std/Bool/True =>
            match big.f0(n) == 0 | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

        /std/print("ok")
        "#,
        declared,
        written,
    )
}

// A field stores a member of at most 64 parts, and names one of more as any term, whose record escapes where its own is answered: `order` stores `big` at 64 field lambdas. The refusal gives `big` one more, so answering `order`, which each field lambda's call of it does, lets `big` escape, and the group is read as it would be with every field lambda called there.
//
// Mutation-checked: with no bound on what a field stores, the refusal is admitted.
#[test]
fn a_member_past_the_bound_is_named_as_any_term() {
    let last = "f63: (Nat) -> Nat }";
    let written = "f63 = (n) => order.ord(n) }";
    control(&wide(64), b"ok")
        .refused(&[
            (last, "f63: (Nat) -> Nat, f64: (Nat) -> Nat }"),
            (
                written,
                "f63 = (n) => order.ord(n), f64 = (n) => order.ord(n) }",
            ),
        ])
        .by_elaborator_in("/Small", |error| {
            matches!(error, curios_elab::Error::PartialInErasedPosition { .. })
        })
        .by_certifier_in("/Small", |error| {
            matches!(error, curios_cert::Error::NotTotal { .. })
        });
}

// A field may store a function, which is the member applied to what the field does not hand it: named bare, named with fewer lists of arguments than its leading lambdas take, and a function of none named as it stands. Each is accepted written either way, and answering the record runs none of them. The refusals have each reach itself at its own argument, through the field.
//
// Mutation-checked: with answering a record calling the function it stores, the controls named bare are refused; with a function of none told from what it answers by its arguments alone, its control is.
#[test]
fn a_field_that_stores_a_function_is_the_function_where_it_is_applied() {
    for stored in ["go", "(n) => go(n)"] {
        stores(
            &fill!(
                r#"
        use /std/{Nat, Eq};

        struct Fun: Type { go: (Nat) -> Nat, size: Nat }

        let fun: Fun = Fun { go = ${stored}, size = 3 }
        and go(n: Nat) -> Nat => match n | 0 => fun.size | p + 1 => fun.go(p) end;

        let read: Eq()(go(2), 3) = Eq/refl();

        let Small(n: Nat) -> /std/Bool/True =>
            match go(n) == 0 | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

        /std/print("ok")
        "#,
                stored,
            ),
            "let read: Eq()(go(2), 3) = Eq/refl();",
            &[
                ("fun.go(p) end", "fun.go(n) end"),
                ("fun.go(p) end", "fun.go(p + 1) end"),
            ],
        );
    }

    for stored in ["go", "() => go()"] {
        stores(
            &fill!(
                r#"
        use /std/{Nat, Eq};

        struct Thunk: Type { go: () -> Nat, size: Nat }

        let thunk: Thunk = Thunk { go = ${stored}, size = 3 }
        and go() -> Nat => thunk.size;

        let read: Eq()(go(), 3) = Eq/refl();

        let Small(_: Nat) -> /std/Bool/True =>
            match go() == 0 | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

        /std/print("ok")
        "#,
                stored,
            ),
            "let read: Eq()(go(), 3) = Eq/refl();",
            &[("=> thunk.size;", "=> thunk.go();")],
        );
    }

    for stored in ["go(k)", "(n) => go(k)(n)"] {
        stores(
            &fill!(
                r#"
        use /std/{Nat, Eq};

        struct Fun: Type { go: (Nat) -> Nat, size: Nat }

        let fun(k: Nat) -> Fun => Fun { go = ${stored}, size = k }
        and go(k: Nat) -> (Nat) -> Nat =>
            (n) => match n | 0 => fun(k).size | p + 1 => fun(k).go(p) end;

        let read(k: Nat) -> Eq()(go(k)(2), k) => Eq/refl();

        let Small(k: Nat) -> /std/Bool/True =>
            match go(k)(2) == 0 | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

        /std/print("ok")
        "#,
                stored,
            ),
            "let read(k: Nat) -> Eq()(go(k)(2), k) => Eq/refl();",
            &[
                ("fun(k).go(p) end", "fun(k).go(n) end"),
                ("fun(k).go(p) end", "fun(k).go(p + 1) end"),
            ],
        );
    }
}

// What a stored function answers where it is applied escapes, as what `(n) => go(n)` answers does: `make` stores `go`, whose record's field lambda reads `make`'s other field. The refusal has that lambda call itself through `make.go`, a recursion no call of `go`'s leading lambdas holds.
//
// Mutation-checked: with a stored function's part calling its leading lambdas alone, the refusal is admitted.
#[test]
fn what_a_stored_function_answers_escapes() {
    stores(
        r#"
        use /std/{Nat, Bool, Eq};

        struct Less: Type { lt: (Nat) -> Bool }

        struct Make: Type { go: (Nat) -> Less, size: Nat }

        let make: Make = Make { go = go, size = 3 }
        and go(n: Nat) -> Less => Less { lt = (m) => make.size + n == m };

        let read(n: Nat, m: Nat) -> Eq()(make.go(n).lt(m), 3 + n == m) => Eq/refl();

        let Small(n: Nat) -> /std/Bool/True =>
            match go(n).lt(n) | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

        /std/print("ok")
        "#,
        "let read(n: Nat, m: Nat) -> Eq()(make.go(n).lt(m), 3 + n == m) => Eq/refl();",
        &[("make.size + n == m }", "make.go(n).lt(m) }")],
    );
}
