//! A list reads as it was made, whatever is written from it since, in whatever order the older lists and the newer are read, and whatever is made of them: lists of 32 elements and more, which an update answers a version of, and of one fewer. And a loop that writes such a list costs by its writes: `curios-emit/README.md`'s decision "A list that is written has a version".

use {crate::test_support::*, curios_common::fill, curios_native::test_support::*, std::iter};

/// A program over [`LIST_PARTS`] and what plain lists print. Each `entry` adds the count of its arguments, which is none, to a length, so nothing of it is computed before it runs.
struct Written {
    /// What it reads that the others do not.
    reads: &'static str,
    program: &'static str,
    prints: &'static str,
}

const WRITTEN: [Written; 8] = [
    Written {
        reads: "each shape a list takes by each thing done to it",
        program: r#"
        -- The list a cell asks something of, then the lists it was made of and those made of it: a list written flat, one joined, a window, and a list once written, twice, written again since, and cut.
        def shaped(shape: Nat, n: Nat) -> List(List(Nat)) =>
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
        def asked(op: Nat, l: List(Nat)) -> List(Nat) =>
            match op
            | 0 => put(l, 3, 801)
            | 1 => [at(l, 3), at(l, 0), at(l, 1)]
            | 2 => cut(l, 2)
            | 3 => [..l, 802]
            | 4 => List/map(l, (y) => y + at(put(l, 4, y), 4) + at(l, 4))
            | _ => [List/fold(l, 0, (y, acc) => mixed(acc, y + at(put(l, 20, acc % 1000), 5)))]
            end;

        -- The answer is read after the list it was asked of was written twice, and then every list it began with.
        def cell(shape: Nat, op: Nat, n: Nat) -> Nat =>
            let made = shaped(shape, n);
            let l = seen(made, 0);
            let answer = asked(op, l);
            let after = put(l, 2, 901);
            let again = put(after, 3, 902);
            List/fold([answer, after, again, ..made], 0, (x, acc) => total(x, acc));

        def entry() -> Io({}) =>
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
        def told(lists: List(List(Nat)), i: Nat, h: Nat) -> Nat =>
            List/fold(lists, h, (l, acc) => mixed(acc, at(l, i)));
        def near(lists: List(List(Nat)), h: Nat) -> Nat =>
            told(lists, 8, told(lists, 7, told(lists, 6, told(lists, 5, h))));

        def chain(n: Nat) -> List(Nat) =>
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

        def bound(n: Nat, times: Nat) -> Nat =>
            let a = put(row(n), 3, 201);
            let b = put(a, 3, 202);
            let h = List/fold(row(times), 0, (k, acc) => mixed(acc, at(a, 4 + k % 20)));
            let c = put(b, 4, 203);
            let g = mixed(mixed(h, at(a, 3)), at(a, 4));
            let d = put(a, 4, 204);
            total(d, total(c, total(b, total(a, g))));

        def snoc(l: List(Nat), x: Nat) -> List(Nat) => [..l, x];
        def ahead(l: List(Nat)) -> List(Nat) => [1, 2, ..l];
        def both(a: List(Nat), b: List(Nat)) -> List(Nat) => [..a, ..b];

        def joined(n: Nat) -> List(Nat) =>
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

        def sweep(l: List(Nat), k: Nat, acc: Nat) -> Nat =>
            match k
            | 0 => acc
            | p + 1 =>
                let here = at(l, p);
                let made = put(l, p - 1, 900000);
                sweep(l, p, mixed(mixed(acc, here), at(made, p - 1)))
            end;

        def entry() -> Io({}) =>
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
        def fill(l: List(Nat), k: Nat, salt: Nat) -> List(Nat) =>
            match k | 0 => l | p + 1 => fill(put(l, p, salt + p), p, salt) end;

        def lives(n: Nat) -> List(Nat) =>
            let a = fill(List/replicate(n, 7), n, 1);
            let b = put(a, 3, 500);
            let c = fill(b, n, 1000);
            let e = fill(put(c, 6, 1), n, 2000);
            [total(e, 0), total(a, 0)];

        def entry() -> Io({}) =>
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
        reads: "a list written and read at the index written in one step, by a loop that has it to itself and by one that has not",
        program: r#"
        def along(l: List(Nat), k: Nat, h: Nat) -> Nat =>
            match k
            | 0 => total(l, h)
            | p + 1 =>
                let made = put(l, p, h % 1000);
                along(made, p, mixed(mixed(h, at(made, p)), at(made, k)))
            end;

        def steps(n: Nat) -> List(Nat) =>
            let a = put(row(n), 3, 500);
            let one = along(List/replicate(n, 7), n, 1);
            let two = along(put(row(n), 0, 401), n, one);
            let three = along(put(a, 4, 600), n, two);
            [one, two, three, total(a, 0)];

        def entry() -> Io({}) =>
            let none = List/length(Proc/args()!);
            List/each([31, 32, 33, 100], (n) => line(steps(n + none)));
        entry()
        "#,
        prints: "668992 424477 896154 334664
606362 121634 708648 374592
894513 177524 684373 612358
823752 344671 327792 455850
",
    },
    Written {
        reads: "one version read and written from again and again, a list read, written, and read newer and older in a step, two lists read in turn at one place, what the step before wrote, and a list handed from loop to loop and then cut",
        program: r#"
        def toggled(v: List(Nat), k: Nat, acc: Nat) -> Nat =>
            match k
            | 0 => acc
            | p + 1 =>
                let i = p % 32;
                let x = at(v, i);
                let made = put(v, i, 9000 + p);
                toggled(v, p, mixed(mixed(acc, x), at(made, i)))
            end;

        def both(l: List(Nat), k: Nat, acc: Nat) -> Nat =>
            match k
            | 0 => total(l, acc)
            | p + 1 =>
                let i = p % 40;
                let a = at(l, i);
                let w = put(l, i, a + 1000);
                let b = at(w, i);
                both(w, p, mixed(mixed(mixed(acc, a), b), at(l, i)))
            end;

        def alternate(a: List(Nat), b: List(Nat), k: Nat, acc: Nat) -> Nat =>
            match k
            | 0 => total(b, total(a, acc))
            | p + 1 =>
                let i = p % 50;
                alternate(b, put(a, i, p), p, mixed(acc, at(a, i)))
            end;

        def raised(l: List(Nat), m: Nat, k: Nat, acc: Nat) -> Nat =>
            match k
            | 0 => total(l, acc)
            | p + 1 =>
                let x = at(l, (p + 1) % (m + 1));
                raised(put(l, p % (m + 1), x + 1), m, p, mixed(acc, x))
            end;

        def between(n: Nat) -> List(Nat) =>
            let v = put(row(n), 0, 701);
            let t = total(v, total(v, 0));
            let w = put(v, 1, 702);
            let win = cut(v, 1);
            let x = put(w, 2, 703);
            [t, total(v, 0), total(w, 0), total(x, 0), total(win, 0), at(v, 1), at(w, 1)];

        def entry() -> Io({}) =>
            let none = List/length(Proc/args()!);
            List/each([31, 32, 40], (k) =>
                let n = k + none;
                let v = put(row(n), 0, 701);
                let () = line([toggled(v, 200, 0), both(v, 200, 0), alternate(v, put(row(64), 0, 702), 200, 0), raised(v, n - 1, 200, 0)])!;
                line(between(n)));
        entry()
        "#,
        prints: "326118 621151 562804 82402
835838 555095 921971 191868 212483 1 702
933576 649703 455365 604560
401524 207932 581055 947931 586993 1 702
933576 748397 917171 278588
244292 436779 611424 875123 580721 1 702
",
    },
    Written {
        reads: "lists that hold the lists they were set from",
        program: r#"
        induct Tree: Type | leaf(Nat) | node(List(Tree)) end

        def sum(t: Tree) -> Nat =>
            match t | leaf(n) => n | node(l) => List/fold(l, 1, (c, acc) => (acc * 3 + sum(c)) % 1000003) end;

        def hold(l: List(Tree), i: Nat, t: Tree) -> List(Tree) =>
            match Bool/holds(i < List/length(l)) | none() => l | some(ok) => List/set(l, i, t, @ok) end;

        def entry() -> Io({}) =>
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
        def reader(l: List(Nat), k: Nat, acc: Nat) -> Io(Nat) =>
            match k
            | 0 => Io/pure(acc)
            | p + 1 =>
                let _ = Io/yield()!;
                reader(l, p, mixed(acc, at(l, p)))
            end;

        def writer(l: List(Nat), k: Nat) -> Io(Nat) =>
            match k
            | 0 => Io/pure(total(l, 0))
            | p + 1 =>
                let made = put(l, p, 9000 + p);
                let _ = Io/yield()!;
                writer(made, p)
            end;

        def together(s: Io/Scope) -> Io(Nat) =>
            let none = List/length(Proc/args()!);
            let a = put(row(40 + none), 3, 500);
            let r = Io/spawn(s, reader(a, 40, 0))!;
            let w = Io/spawn(s, writer(a, 40))!;
            let read = Io/Task/join(r)!;
            let wrote = Io/Task/join(w)!;
            Io/pure(total(a, mixed(Option/unwrap_or(read, 0), Option/unwrap_or(wrote, 0))));

        def entry() -> Io({}) =>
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
        def tables(l: List(Nat), i: Nat, held: List(Table)) -> List(Table) =>
            match i
            | 0 => held
            | j + 1 =>
                let written = put(l, j, 500 + j);
                tables(put(written, j + 1, 600 + j), j, [..held, Table { cells = written, n = j }])
            end;
        def kept(n: Nat) -> List(Nat) =>
            let held = tables(row(n), 4, []);
            List/map([..held, ..held], (t) => mixed(mixed(at(t.cells, t.n), at(t.cells, t.n + 1)), at(t.cells, 3)));
        def flat(n: Nat) -> List(Nat) =>
            let a = put(row(n), 3, 501);
            let f = [..a, 7, 8];
            let b = put(a, 3, 502);
            [at(f, 3), at(f, n), at(f, n + 1), at(b, 3), at(a, 3)];
        def entry() -> Io({}) =>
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
            String::from_utf8_lossy(&run(&fill!(
                "${LIST_PARTS}\n${program}",
                LIST_PARTS,
                program
            ))),
            prints,
            "{reads}"
        );
    }
}

/// Twice the writes collect about twice as often, in each loop. One that copied its list at each write would allocate four times as much, sixteen gigabytes at the larger size, and collect as many times as often. What is counted is what is allocated: the steps a read of an older list takes are none of it.
#[test]
fn a_loop_that_writes_a_list_collects_by_its_writes() {
    let compiled = compiled_of(&writing_loops());

    for (name, digit) in WRITING_LOOPS {
        let [writes, twice] = [32_000, 64_000]
            .map(|size| collected(|| run_loop(&compiled, digit, size)).1.collections);
        assert!(
            twice <= 2 * writes + 4,
            "{name}: {writes} collections at 32,000 elements and {twice} at 64,000"
        );
    }
}

/// A list of 4,000 elements, one of them written and all of them read as many times as the program's size.
const READ_WHOLE_EACH_ROUND: &str = r#"
${parts}

def reread(l: List(Nat), k: Nat, h: Nat) -> Nat =>
    match k
    | 0 => h
    | p + 1 =>
        let made = put(l, p % 4000, h % 1000);
        reread(made, p, total(made, h))
    end;

def entry() -> Io({}) =>
    let asked = size()!;
    line([reread(grown([asked], 3999), asked / 10, 0)]);

entry()
"#;

/// A loop that writes one element of its list and then reads them all copies it no more often than its writes alone would, reading being no reason to keep a payload from the next write: 8,000 rounds over 4,000 elements copy it twice and collect as none do, where a copy a round would allocate 128 megabytes.
#[test]
fn a_loop_that_reads_its_list_whole_after_each_write_copies_it_as_its_writes_do() {
    let compiled = compiled_of(&fill!(READ_WHOLE_EACH_ROUND, parts = loop_parts()));
    let [none, rounds] =
        [0, 8_000].map(|rounds| collected(|| run_loop(&compiled, 0, rounds)).1.collections);

    assert!(
        rounds <= none + 1,
        "{none} collections before the first round and {rounds} after 8,000"
    );
}

/// Operations drawn from a seed over 36 lists of 31 to 64 elements, held in a list long enough to be written in place itself: writes, with the older list read before and after; windows, joins, maps and folds, some of which write the list they walk; and a comparison. `${seeds}` seeds are run, `${steps}` operations each, and each prints a digest of what was read and of every list left. The seed waits for the program's arguments, so nothing of it is computed before it runs.
const DRAWN: &str = r#"
${LIST_PARTS}

def kept(pool: List(List(Nat)), a: Nat, l: List(Nat)) -> List(List(Nat)) =>
    match Bool/holds(a < List/length(pool)) | none() => pool | some(ok) => List/set(pool, a, l, @ok) end;

def step(op: Nat, a: Nat, b: Nat, i: Nat, x: Nat, pool: List(List(Nat)), h: Nat) -> {List(List(Nat)), Nat} =>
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

def next(s: Nat) -> Nat => (s * 4005 + 1) % 262139;

def going(k: Nat, s: Nat, pool: List(List(Nat)), h: Nat) -> Nat =>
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

def begun(none: Nat) -> List(List(Nat)) =>
    List/map(List/range(0, 36), (k) =>
        List/range(k + none, k + match k % 5 | 0 => 31 | 1 => 32 | 2 => 33 | 3 => 40 | _ => 64 end));

def entry() -> Io({}) =>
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
        run(&fill!(DRAWN, LIST_PARTS, seeds = SEEDS, steps = STEPS)),
        expected.as_bytes()
    );
}
