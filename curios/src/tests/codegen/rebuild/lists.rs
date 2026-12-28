//! An update of a list something else still holds: it answers a list of its own, whatever holds the first one, and writes into the list where nothing does.

use {super::test_support::*, curios_common::fill};

/// An update of a list, and what is held beside it.
struct Held {
    /// What holds the list, or the one element of it that is a list, past its update.
    by: &'static str,
    /// The definitions, a `probe` among them.
    definitions: &'static str,
    /// The part of the definitions that holds the list, and what stands there in the control, where nothing does.
    apart: (&'static str, &'static str),
    /// What `probe(2)` answers, held and in the control.
    answers: (&'static str, &'static str),
    /// The updates of another list that both programs write into it, nothing holding that one in either.
    besides: usize,
}

const UPDATES: [Held; 11] = [
    Held {
        by: "a closure",
        definitions: r#"
        def probe(n: Nat) -> Nat =>
            let xs = pick(n, [n, n + 1], [n + 2, n]);
            let zs = pick(n, [n + 2, n], [n, n]);
            let f = pick(n, () => first(xs), () => n);
            let ys = raise(xs);
            f() * 1000 + first(ys);
        "#,
        apart: ("first(xs)", "first(zs)"),
        answers: ("2012", "4012"),
        besides: 0,
    },
    Held {
        by: "a row",
        definitions: r#"
        struct Hold: Type { a: List(Nat), b: Nat }
        def probe(n: Nat) -> Nat =>
            let xs = pick(n, [n, n + 1], [n + 2, n]);
            let zs = pick(n, [n + 2, n], [n, n]);
            let h = pick(n, Hold { a = xs, b = n }, Hold { a = [n, n], b = n + 1 });
            let ys = raise(xs);
            first(h.a) * 1000 + first(ys);
        "#,
        apart: ("a = xs", "a = zs"),
        answers: ("2012", "4012"),
        besides: 0,
    },
    Held {
        by: "a row under a second name",
        definitions: r#"
        struct Hold: Type { a: List(Nat), b: Nat }
        def probe(n: Nat) -> Nat =>
            let xs = pick(n, [n, n + 1], [n + 2, n]);
            let zs = pick(n, [n + 2, n], [n, n]);
            let h = pick(n, Hold { a = xs, b = n }, Hold { a = [n, n], b = n + 1 });
            let g = pick(n + 2, h, Hold { a = zs, b = n });
            let ys = raise(h.a);
            first(g.a) * 1000 + first(ys);
        "#,
        apart: (
            "n + 2, h, Hold { a = zs, b = n }",
            "n + 2, Hold { a = zs, b = n }, Hold { a = [n, n], b = n }",
        ),
        answers: ("2012", "4012"),
        besides: 0,
    },
    Held {
        by: "another list",
        definitions: r#"
        def probe(n: Nat) -> Nat =>
            let xs = pick(n, [n, n + 1], [n + 2, n]);
            let zs = pick(n, [n + 2, n], [n, n]);
            let rows = pick(n, [xs, [n, n]], [[n, n], [n, n]]);
            let ys = raise(xs);
            match 0 < List/length(rows) | false => 0 | true => first(List/get(rows, 0)) * 1000 + first(ys) end;
        "#,
        apart: ("[xs, [n, n]]", "[zs, [n, n]]"),
        answers: ("2012", "4012"),
        besides: 0,
    },
    Held {
        by: "a list folded afterwards",
        definitions: r#"
        def probe(n: Nat) -> Nat =>
            let rows = pick(n, [[n, n + 1], [n + 2, n]], [[n, n], [n, n]]);
            let i = n - 2;
            let j = n % 2;
            let other = pick(n, [[n + 2, n], [n + 2, n]], [[n, n], [n, n]]);
            match i + j < List/length(rows) | false => 0 | true =>
            let c = raise(List/get(rows, i + j));
            List/fold(rows, 0, (r, s) => s + first(r)) * 1000 + first(c)
            end;
        "#,
        apart: ("fold(rows", "fold(other"),
        answers: ("6012", "8012"),
        besides: 0,
    },
    Held {
        by: "a second parameter of the loop that updates it",
        definitions: r#"
        def go(k: Nat, xs: List(Nat), seen: List(Nat)) -> Nat =>
            match k
            | 0 => let ys = raise(xs); first(seen) * 1000 + first(ys)
            | j + 1 => go(j, xs, xs)
            end;
        def probe(n: Nat) -> Nat =>
            let xs = pick(n, [n, n + 1], [n + 2, n]);
            let zs = pick(n, [n + 2, n], [n, n]);
            go(n, xs, zs);
        "#,
        apart: ("go(j, xs, xs)", "go(j, raise(xs), seen)"),
        answers: ("2012", "4032"),
        besides: 0,
    },
    Held {
        by: "a list read again at an index equal at run time",
        definitions: r#"
        def zero(xs: List(Nat)) -> Nat =>
            match 0 < List/length(xs) | false => 2 | true => match List/get(xs, 0) | 0 => 1 | _ => 5 end end;
        def probe(n: Nat) -> Nat =>
            let rows = pick(n, [[n - 2, n + 1], [n + 2, n]], [[n, n], [n, n]]);
            let i = n - 2;
            let j = n % 2;
            match i < List/length(rows) | false => 0 | true =>
            let c = raise(List/get(rows, i));
            match j < List/length(rows) | false => 0 | true =>
            let m = zero(List/get(rows, j));
            m * 1000 + first(c)
            end end;
        "#,
        apart: (
            r#"match i < List/length(rows) | false => 0 | true =>
            let c = raise(List/get(rows, i));
            match j < List/length(rows) | false => 0 | true =>
            let m = zero(List/get(rows, j));
            "#,
            r#"match j < List/length(rows) | false => 0 | true =>
            let m = zero(List/get(rows, j));
            match i < List/length(rows) | false => 0 | true =>
            let c = raise(List/get(rows, i));
            "#,
        ),
        answers: ("1010", "1010"),
        besides: 0,
    },
    Held {
        by: "a loop's parameter, as the last round's element",
        definitions: r#"
        def go(n: Nat, rows: List(List(Nat)), k: Nat, i: Nat, p: List(Nat)) -> Nat =>
            match i < List/length(rows)
            | false => 0
            | true =>
                let e = List/get(rows, i);
                match k
                | 0 => let c = raise(e); first(p) * 1000 + first(c)
                | m + 1 => go(n, rows, m, i * 2, e)
                end
            end;
        def probe(n: Nat) -> Nat =>
            let rows = pick(n, [[n, n + 1], [n + 2, n]], [[n, n], [n, n]]);
            go(n, rows, n, 0, [n, n]);
        "#,
        apart: ("i * 2, e)", "i * 2, [n, n + 1])"),
        answers: ("2012", "2012"),
        besides: 0,
    },
    Held {
        by: "a loop's parameter, past an update of the list around it",
        definitions: r#"
        def go(n: Nat, rows: List(List(Nat)), k: Nat, i: Nat, p: List(Nat)) -> Nat =>
            match i < List/length(rows)
            | false => 0
            | true =>
                let e = List/get(rows, i);
                match k
                | 0 => 
                    let ys = List/set(rows, i, [n + 2, n]);
                    match 1 < List/length(ys) | false => 0 | true =>
                    let c = raise(List/get(ys, 1));
                    first(p) * 1000 + first(c)
                    end
                | m + 1 => go(n, rows, m, i + 1, e)
                end
            end;
        def probe(n: Nat) -> Nat =>
            let rows = pick(n, [[n, n], [n + 1, n], [n + 2, n]], [[n, n], [n, n], [n, n]]);
            go(n, rows, n, 0, [n, n]);
        "#,
        apart: ("i + 1, e)", "i + 1, [n + 1, n])"),
        answers: ("3013", "3013"),
        besides: 1,
    },
    Held {
        by: "a read of it past a second update",
        definitions: r#"
        def probe(n: Nat) -> Nat =>
            let xs = pick(n, [n, n + 1], [n + 2, n]);
            let ys = raise(xs);
            let zs = raise(ys);
            first(xs) * 1000 + first(zs);
        "#,
        apart: ("first(xs)", "n"),
        answers: ("2022", "2022"),
        besides: 0,
    },
    Held {
        by: "a structure an accessor reads",
        definitions: r#"
        def zero(xs: List(Nat)) -> Nat =>
            match 0 < List/length(xs) | false => 2 | true => match List/get(xs, 0) | 0 => 1 | _ => 5 end end;
        struct Four: Type { c0: List(Nat), c1: List(Nat), c2: List(Nat), c3: List(Nat) }
        def four(n: Nat, a: List(Nat)) -> Four => Four { c0 = a, c1 = [n + 1, n], c2 = [n + 2, n], c3 = [n + 3, n] };
        def item(w: Four, k: Nat) -> List(Nat) => match k | 0 => w.c0 | 1 => w.c1 | 2 => w.c2 | _ => w.c3 end;
        def probe(n: Nat) -> Nat =>
            let xs = pick(n, [n - 2, n + 1], [n + 2, n]);
            let w = pick(n, four(n, xs), four(n + 1, [n, n]));
            let c = raise(item(w, n - 2));
            let m = zero(item(w, n % 2));
            m * 1000 + first(c);
        "#,
        apart: (
            r#"let c = raise(item(w, n - 2));
            let m = zero(item(w, n % 2));
            "#,
            r#"let m = zero(item(w, n % 2));
            let c = raise(item(w, n - 2));
            "#,
        ),
        answers: ("1010", "1010"),
        besides: 0,
    },
];

/// Each update reads the list it was handed as it was, under what still holds it, and writes into it in the control: the control is what says the first program would have been written into. What both write besides is another list.
#[test]
fn an_update_of_a_list_is_written_into_it_only_where_nothing_holds_it() {
    for Held {
        by,
        definitions,
        apart: (held, free),
        answers,
        besides,
    } in UPDATES
    {
        assert_eq!(definitions.matches(held).count(), 1, "held by {by}");
        let control = definitions.replace(held, free);
        for (definitions, answer, in_place) in
            [(definitions, answers.0, false), (&control, answers.1, true)]
        {
            let source = program(
                &fill!("${PARTS}\n${definitions}", PARTS, definitions),
                "probe(n)",
            );
            let (_, module) = modules(&source);
            let (status, output) = run(&module, "2");
            assert_eq!(status, 0, "held by {by}: {source}");
            assert_eq!(
                String::from_utf8_lossy(&output).trim(),
                answer,
                "held by {by}: {source}"
            );
            assert_eq!(
                overwrites(&module) > besides,
                in_place,
                "held by {by}: {source}"
            );
        }
    }
}
