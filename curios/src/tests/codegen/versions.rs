//! A list reads as it was made, whatever is written from it since, in whatever order the older lists and the newer are read, and whatever is made of them: lists of 32 elements and more, and of one fewer.

use {crate::test_support::*, curios_common::fill, std::iter};

/// What every program here is written with: a list written, read, cut and folded into a number, an index past its end answering it as it is or a number of its own.
const PARTS: &str = r#"
use /std/{Bool, Io, List, Nat, Option, Proc, Str, print}

let put(l: List(Nat), i: Nat, x: Nat) -> List(Nat) =>
    match Bool/holds(i < List/length(l)) | none() => l | some(ok) => List/set(l, i, x, @ok) end;

let at(l: List(Nat), i: Nat) -> Nat =>
    match List/try_get(l, i) | some(x) => x | none() => 777 end;

let mixed(h: Nat, x: Nat) -> Nat => (h * 31 + x + 7) % 1000003;

let total(l: List(Nat), h: Nat) -> Nat => List/fold(l, h, (x, acc) => mixed(acc, x));

let cut(l: List(Nat), k: Nat) -> List(Nat) =>
    match Bool/holds(k <= List/length(l)) | none() => l | some(ok) => List/drop(l, k, @ok) end;

let first(l: List(Nat), k: Nat) -> List(Nat) =>
    match Bool/holds(k <= List/length(l)) | none() => [] | some(ok) => List/take(l, k, @ok) end;

let seen(pool: List(List(Nat)), a: Nat) -> List(Nat) =>
    match List/try_get(pool, a) | some(l) => l | none() => [] end;

let row(n: Nat) -> List(Nat) => List/range(0, n);

let line(numbers: List(Nat)) -> Io({}) =>
    print(Str/concat(Str/join(List/map(numbers, (x) => Nat/to_str(x)), " "), "\n"));
"#;

/// A program over [`PARTS`] and what plain lists print. Each `entry` adds the count of its arguments, which is none, to a length, so nothing of it is computed before it runs.
struct Written {
    /// What it reads that the others do not.
    reads: &'static str,
    program: &'static str,
    prints: &'static str,
}

const WRITTEN: [Written; 6] = [
    Written {
        reads: "each shape a list takes by each thing done to it",
        program: r#"
        -- The list a cell asks something of, then the lists it was made of and those made of it: a list written flat, one joined, a window, and a list once written, twice, written again since, and cut.
        let shaped(shape: Nat, n: Nat) -> List(List(Nat)) =>
            match shape
            | 0 => [List/map(row(n), (x) => x + 1)]
            | 1 =>
                let low = first(row(n), 9);
                [[..cut(row(n), 9), ..low], low]
            | 2 => [cut(row(n + 1), 1)]
            | 3 => [put(row(n), 0, 701)]
            | 4 =>
                let once = put(row(n), 0, 701);
                [put(once, 1, 702), once]
            | 5 =>
                let once = put(row(n), 0, 701);
                let twice = put(once, 1, 702);
                [once, twice, put(twice, 1, 703)]
            | _ =>
                let once = put(row(n), 0, 701);
                [once, cut(once, 1)]
            end;

        -- An answer over `l`: a write, reads, a window, a join, a map whose function writes `l`, and a fold whose function does.
        let asked(op: Nat, l: List(Nat)) -> List(Nat) =>
            match op
            | 0 => put(l, 3, 801)
            | 1 => [at(l, 3), at(l, 0), at(l, 1)]
            | 2 => cut(l, 2)
            | 3 => [..l, 802]
            | 4 => List/map(l, (y) => y + at(put(l, 4, y), 4) + at(l, 4))
            | _ => [List/fold(l, 0, (y, acc) => mixed(acc, y + at(put(l, 20, acc % 1000), 5)))]
            end;

        -- The answer is read after the list it was asked of was written twice, and then every list it began with.
        let cell(shape: Nat, op: Nat, n: Nat) -> Nat =>
            let made = shaped(shape, n);
            let l = seen(made, 0);
            let answer = asked(op, l);
            let after = put(l, 2, 901);
            let again = put(after, 3, 902);
            List/fold([answer, after, again, ..made], 0, (x, acc) => total(x, acc));

        let entry() -> Io({}) =>
            let none = List/length(Proc/args()!);
            List/each([31, 32, 33], (n) =>
                List/each(row(7), (shape) =>
                    line(List/map(row(6), (op) => cell(shape, op, n + none)))));
        entry()
        "#,
        prints: "53378 168220 348534 211249 609527 760068
878412 770621 57827 507131 667294 67180
53378 168220 348534 211249 609527 760068
368123 901083 881821 199517 251390 36007
680672 564031 694400 671326 431776 821697
174222 680882 967660 773245 362072 770386
674319 89492 903940 863210 50014 840159
513583 229053 460113 705657 380189 479501
958944 428525 752634 314867 437021 527800
513583 229053 460113 705657 380189 479501
645443 393563 112871 327749 982200 465211
636746 350319 442614 992864 15647 981709
441160 232683 555339 948841 658736 402387
783978 29171 344244 799577 552251 827364
699379 398001 179649 536377 260917 407489
404368 911467 358451 250729 193292 245192
699379 398001 179649 536377 260917 407489
634820 467797 684328 468737 617965 854955
905490 571148 237009 156084 169342 673104
998129 62844 789091 741999 857572 838913
560829 210799 242514 535935 156412 617849
",
    },
    Written {
        reads: "two writes at one index, a list read as many times as it is long and one more, a list of four made from it since, and one written that was joined",
        program: r#"
        let told(lists: List(List(Nat)), i: Nat, h: Nat) -> Nat =>
            List/fold(lists, h, (l, acc) => mixed(acc, at(l, i)));
        let near(lists: List(List(Nat)), h: Nat) -> Nat =>
            told(lists, 8, told(lists, 7, told(lists, 6, told(lists, 5, h))));

        let chain(n: Nat) -> List(Nat) =>
            let a = put(row(n), 5, 101);
            let b = put(a, 5, 102);
            let c = put(b, 6, 103);
            let d = put(c, 5, 104);
            let e = put(d, 7, 105);
            let one = near([a, b, c, d, e], 0);
            let two = near([a, b, c, d, e], total(c, one));
            let f = put(c, 5, 106);
            let three = near([a, b, c, d, e, f], two);
            let whole = List/fold([a, b, c, d, e, f], three, (l, acc) => total(l, acc));
            [one, two, three, near([a, b, c, d, e, f], whole)];

        let bound(n: Nat, times: Nat) -> Nat =>
            let a = put(row(n), 3, 201);
            let b = put(a, 3, 202);
            let h = List/fold(row(times), 0, (k, acc) => mixed(acc, at(a, 4 + k % 20)));
            let c = put(b, 4, 203);
            let g = mixed(mixed(h, at(a, 3)), at(a, 4));
            let d = put(a, 4, 204);
            total(d, total(c, total(b, total(a, g))));

        let snoc(l: List(Nat), x: Nat) -> List(Nat) => [..l, x];
        let ahead(l: List(Nat)) -> List(Nat) => [1, 2, ..l];
        let both(a: List(Nat), b: List(Nat)) -> List(Nat) => [..a, ..b];

        let joined(n: Nat) -> List(Nat) =>
            let a = put(row(n), 3, 301);
            let b = put(a, 3, 302);
            let l = snoc(a, 9);
            let r = ahead(a);
            let m = both(b, a);
            let ends(h: Nat) -> Nat =>
                let hl = mixed(mixed(mixed(h, at(l, 3)), at(l, 4)), at(l, n));
                let hr = mixed(mixed(mixed(hl, at(r, 1)), at(r, 5)), at(r, 6));
                mixed(mixed(mixed(mixed(hr, at(m, 3)), at(m, 4)), at(m, n + 3)), at(m, n + 4));
            let one = ends(0);
            let c = put(b, 3, 303);
            let d = put(a, 4, 304);
            let two = ends(total(c, total(d, one)));
            [one, total(m, total(r, total(l, two)))];

        let sweep(l: List(Nat), k: Nat, acc: Nat) -> Nat =>
            match k
            | 0 => acc
            | p + 1 =>
                let here = at(l, p);
                let made = put(l, p - 1, 900000);
                sweep(l, p, mixed(mixed(acc, here), at(made, p - 1)))
            end;

        let entry() -> Io({}) =>
            let none = List/length(Proc/args()!);
            List/each([31, 32, 33, 64], (k) =>
                let n = k + none;
                let () = line(chain(n))!;
                let () = line([bound(n, n - 1), bound(n, n), bound(n, n + 1)])!;
                let () = line(joined(n))!;
                line([sweep(put(row(n), 0, 401), n, 0)]));
        entry()
        "#,
        prints: "795237 692813 934154 4004
413123 33613 58943
766233 997799
381961
795237 697806 278378 422640
910048 626799 63817
766233 48056
556333
795237 223053 911404 508618
982278 842428 431377
766233 124985
514957
795237 756972 478153 725883
411554 617912 337371
766233 14111
642458
",
    },
    Written {
        reads: "a list handed to a loop that has it to itself, set from one that is read afterwards",
        program: r#"
        let fill(l: List(Nat), k: Nat, salt: Nat) -> List(Nat) =>
            match k | 0 => l | p + 1 => fill(put(l, p, salt + p), p, salt) end;

        let lives(n: Nat) -> List(Nat) =>
            let a = fill(List/replicate(n, 7), n, 1);
            let b = put(a, 3, 500);
            let c = fill(b, n, 1000);
            let e = fill(put(c, 6, 1), n, 2000);
            [total(e, 0), total(a, 0)];

        let entry() -> Io({}) =>
            let none = List/length(Proc/args()!);
            List/each([31, 32, 33, 100], (n) => line(lives(n + none)));
        entry()
        "#,
        prints: "221542 586993
869822 196768
966443 99830
316877 523231
",
    },
    Written {
        reads: "lists that hold the lists they were set from",
        program: r#"
        induct Tree: Type | leaf(Nat) | node(List(Tree)) end

        let sum(t: Tree) -> Nat =>
            match t | leaf(n) => n | node(l) => List/fold(l, 1, (c, acc) => (acc * 3 + sum(c)) % 1000003) end;

        let hold(l: List(Tree), i: Nat, t: Tree) -> List(Tree) =>
            match Bool/holds(i < List/length(l)) | none() => l | some(ok) => List/set(l, i, t, @ok) end;

        let entry() -> Io({}) =>
            let none = List/length(Proc/args()!);
            let a = hold(List/map(row(40 + none), (k) => Tree/leaf(k)), 0, Tree/leaf(9));
            let b = hold(a, 1, Tree/node(a));
            let c = hold(b, 2, Tree/node(b));
            let d = hold(a, 3, Tree/node(c));
            let e = hold(d, 3, Tree/node(d));
            line(List/map([e, d, c, b, a, e], (l) => sum(Tree/node(l))));
        entry()
        "#,
        prints: "288448 12656 133069 737603 373718 288448
",
    },
    Written {
        reads: "a list one task reads while another writes from it",
        program: r#"
        let reader(l: List(Nat), k: Nat, acc: Nat) -> Io(Nat) =>
            match k
            | 0 => Io/pure(acc)
            | p + 1 =>
                let _ = Io/yield()!;
                reader(l, p, mixed(acc, at(l, p)))
            end;

        let writer(l: List(Nat), k: Nat) -> Io(Nat) =>
            match k
            | 0 => Io/pure(total(l, 0))
            | p + 1 =>
                let made = put(l, p, 9000 + p);
                let _ = Io/yield()!;
                writer(made, p)
            end;

        let together(s: Io/Scope) -> Io(Nat) =>
            let none = List/length(Proc/args()!);
            let a = put(row(40 + none), 3, 500);
            let r = Io/spawn(s, reader(a, 40, 0))!;
            let w = Io/spawn(s, writer(a, 40))!;
            let read = Io/Task/join(r)!;
            let wrote = Io/Task/join(w)!;
            Io/pure(total(a, mixed(Option/unwrap_or(read, 0), Option/unwrap_or(wrote, 0))));

        let entry() -> Io({}) =>
            let n = Io/scope(together)!;
            line([n]);
        entry()
        "#,
        prints: "779576
",
    },
    Written {
        reads: "a list kept in a field read at an index alone, and one joined into a flat list, each written again since",
        program: r#"
        struct Table: pub Type { cells: List(Nat), n: Nat }
        -- Each table keeps a list written from the one before it, and is written on after it is kept.
        let tables(l: List(Nat), i: Nat, held: List(Table)) -> List(Table) =>
            match i
            | 0 => held
            | j + 1 =>
                let written = put(l, j, 500 + j);
                tables(put(written, j + 1, 600 + j), j, [..held, Table { cells = written, n = j }])
            end;
        let kept(n: Nat) -> List(Nat) =>
            let held = tables(row(n), 4, []);
            List/map([..held, ..held], (t) => mixed(mixed(at(t.cells, t.n), at(t.cells, t.n + 1)), at(t.cells, 3)));
        let flat(n: Nat) -> List(Nat) =>
            let a = put(row(n), 3, 501);
            let f = [..a, 7, 8];
            let b = put(a, 3, 502);
            [at(f, 3), at(f, n), at(f, n + 1), at(b, 3), at(a, 3)];
        let entry() -> Io({}) =>
            let none = List/length(Proc/args()!);
            List/each([31, 32, 33], (k) =>
                let n = k + none;
                let () = line(kept(n))!;
                line(flat(n)));
        entry()
        "#,
        prints: "484234 498742 497849 496857 484234 498742 497849 496857
501 7 8 502 501
484234 498742 497849 496857 484234 498742 497849 496857
501 7 8 502 501
484234 498742 497849 496857 484234 498742 497849 496857
501 7 8 502 501
",
    },
];

#[test]
fn a_written_list_prints_what_plain_lists_print() {
    for Written {
        reads,
        program,
        prints,
    } in WRITTEN
    {
        assert_eq!(
            String::from_utf8_lossy(&run(&fill!("${PARTS}\n${program}", PARTS, program))),
            prints,
            "{reads}"
        );
    }
}

/// Operations drawn from a seed over 36 lists of 31 to 64 elements, held in a list long enough to be written in place itself: writes, with the older list read before and after; windows, joins, maps and folds, some of which write the list they walk; and a comparison. `${seeds}` seeds are run, `${steps}` operations each, and each prints a digest of what was read and of every list left. The seed waits for the program's arguments, so nothing of it is computed before it runs.
const DRAWN: &str = r#"
${PARTS}

let kept(pool: List(List(Nat)), a: Nat, l: List(Nat)) -> List(List(Nat)) =>
    match Bool/holds(a < List/length(pool)) | none() => pool | some(ok) => List/set(pool, a, l, @ok) end;

let step(op: Nat, a: Nat, b: Nat, i: Nat, x: Nat, pool: List(List(Nat)), h: Nat) -> {List(List(Nat)), Nat} =>
    let la = seen(pool, a);
    let lb = seen(pool, b);
    match op
    | 0 => (kept(pool, b, put(la, i, x)), h)
    | 1 => (kept(pool, a, put(la, i, x)), h)
    | 2 => (pool, mixed(h, at(la, i)))
    | 3 =>
        let made = put(la, i, x);
        (kept(pool, b, made), mixed(mixed(h, at(made, i)), at(la, i)))
    | 4 =>
        let made = put(put(la, i, x), (i + 1) % 64, x + 1);
        (kept(pool, b, made), total(la, total(made, h)))
    | 5 => (kept(pool, b, [..cut(la, i), ..first(la, i)]), h)
    | 6 => (kept(pool, b, List/map(la, (y) => (y + at(lb, i)) % 1000)), h)
    | 7 => (kept(pool, b, List/map(la, (y) => (y + at(put(la, i, y), i) + at(la, i)) % 1000)), h)
    | 8 => (pool, List/fold(la, h, (y, acc) => mixed(acc, y + at(put(lb, i, acc % 1000), (i + 3) % 40))))
    | 9 => (pool, mixed(h, match la == put(la, i, at(la, i)) | true => 1 | false => 0 end))
    | 10 => (kept(pool, b, [..cut(la, 1), x]), h)
    | 11 =>
        let window = cut(la, i);
        let made = put(la, (i + 2) % 40, x);
        (kept(pool, b, made), total(window, total(made, h)))
    | 12 =>
        let joined = [..la, x];
        let made = put(la, i, x + 5);
        (kept(pool, b, made), mixed(mixed(h, at(joined, i)), at(joined, List/length(la))))
    | _ => (kept(pool, b, put(put(la, i, x), i, x + 1)), mixed(h, at(lb, i)))
    end;

let next(s: Nat) -> Nat => (s * 4005 + 1) % 262139;

let going(k: Nat, s: Nat, pool: List(List(Nat)), h: Nat) -> Nat =>
    match k
    | 0 => List/fold(pool, h, (l, acc) => total(l, acc))
    | p + 1 =>
        let s1 = next(s);
        let s2 = next(s1);
        let s3 = next(s2);
        let s4 = next(s3);
        let (left, read) = step(s1 % 14, s2 % 36, (s2 / 36) % 36, s3 % 48, s4 % 1000, pool, h);
        going(p, s4, left, read)
    end;

let begun(none: Nat) -> List(List(Nat)) =>
    List/map(List/range(0, 36), (k) =>
        List/range(k + none, k + match k % 5 | 0 => 31 | 1 => 32 | 2 => 33 | 3 => 40 | _ => 64 end));

let entry() -> Io({}) =>
    let none = List/length(Proc/args()!);
    List/each(List/range(1, ${seeds} + 1), (seed) =>
        print(Str/concat(Nat/to_str(going(${steps}, seed * 6151 + none, begun(none), 0)), "\n")));

entry()
"#;

/// What [`DRAWN`] prints for `seed`, over vectors copied at each write.
fn drawn(seed: u64, steps: usize) -> u64 {
    let put = |list: &[u64], at: usize, x: u64| {
        let mut list = list.to_vec();
        if let Some(slot) = list.get_mut(at) {
            *slot = x;
        }
        list
    };
    let at = |list: &[u64], at: usize| list.get(at).copied().unwrap_or(777);
    let mixed = |h: u64, x: u64| (h * 31 + x + 7) % 1_000_003;
    let total = |list: &[u64], h: u64| list.iter().fold(h, |h, x| mixed(h, *x));
    let split = |list: &[u64], at: usize| match at <= list.len() {
        true => (list[..at].to_vec(), list[at..].to_vec()),
        false => (Vec::new(), list.to_vec()),
    };
    let mut pool = (0..36u64)
        .map(|k| (k..k + [31, 32, 33, 40, 64][(k % 5) as usize]).collect::<Vec<_>>())
        .collect::<Vec<_>>();
    let mut state = seed * 6151;
    let mut draws = iter::from_fn(|| {
        state = (state * 4005 + 1) % 262_139;
        Some(state)
    });
    let mut h = 0;
    for _ in 0..steps {
        let [op, lists, place, value] = [(); 4].map(|()| draws.next().expect("a draw a call"));
        let (a, b) = ((lists % 36) as usize, (lists / 36 % 36) as usize);
        let (i, x) = ((place % 48) as usize, value % 1000);
        let (la, lb) = (pool[a].clone(), pool[b].clone());
        match op % 14 {
            0 => pool[b] = put(&la, i, x),
            1 => pool[a] = put(&la, i, x),
            2 => h = mixed(h, at(&la, i)),
            3 => {
                let made = put(&la, i, x);
                h = mixed(mixed(h, at(&made, i)), at(&la, i));
                pool[b] = made;
            }
            4 => {
                let made = put(&put(&la, i, x), (i + 1) % 64, x + 1);
                h = total(&la, total(&made, h));
                pool[b] = made;
            }
            5 => {
                let (before, after) = split(&la, i);
                pool[b] = [after, before].concat();
            }
            6 => pool[b] = la.iter().map(|y| (y + at(&lb, i)) % 1000).collect(),
            7 => {
                let written = |y: u64| at(&put(&la, i, y), i);
                pool[b] = la
                    .iter()
                    .map(|y| (y + written(*y) + at(&la, i)) % 1000)
                    .collect();
            }
            8 => {
                h = la.iter().fold(h, |h, y| {
                    mixed(h, y + at(&put(&lb, i, h % 1000), (i + 3) % 40))
                });
            }
            9 => h = mixed(h, 1),
            10 => pool[b] = [split(&la, 1).1, vec![x]].concat(),
            11 => {
                let made = put(&la, (i + 2) % 40, x);
                h = total(&split(&la, i).1, total(&made, h));
                pool[b] = made;
            }
            12 => {
                let joined = [la.clone(), vec![x]].concat();
                h = mixed(mixed(h, at(&joined, i)), at(&joined, la.len()));
                pool[b] = put(&la, i, x + 5);
            }
            _ => {
                h = mixed(h, at(&lb, i));
                pool[b] = put(&put(&la, i, x), i, x + 1);
            }
        }
    }

    pool.iter().fold(h, |h, list| total(list, h))
}

/// Every list drawn reads as vectors copied at each write do, in orders no program written for one shape has.
#[test]
fn lists_written_in_a_drawn_order_print_what_vectors_print() {
    const SEEDS: u64 = 4;
    const STEPS: usize = 2000;
    let expected = (1..=SEEDS)
        .map(|seed| format!("{}\n", drawn(seed, STEPS)))
        .collect::<String>();

    assert_eq!(
        run(&fill!(DRAWN, PARTS, seeds = SEEDS, steps = STEPS)),
        expected.as_bytes()
    );
}
