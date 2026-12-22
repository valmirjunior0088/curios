//! A part of a tree held under a second name while the tree, or the part, is written: a program for each way a part gets a name, over every part, every write and every reader, answering alike whether it rebuilds in place or not, and rebuilding in place where the part is another tree's.

use {super::test_support::*, curios_common::fill, curios_cps::Module};

/// The argument every program runs at: even, so that `pick` and a join answer the part and not what stands beside it, and deep enough that a search goes down to a part before it stops.
const ARGUMENT: &str = "2";

// Each probe has a tree type and functions of its own. The optimizer keeps one of two equal calls, so two probes building a tree by one call would hold one tree between them, which neither may write; and what one probe shares at a slot of a type, or hands a function, is shared wherever the slot or the parameter is read.

/// The tree of probe `i`, with a list at each node: how one is built and read, and how a list is read and written.
const TREE: &str = r#"
induct Tree${i}: Type
| leaf(Nat, Nat)
| node(Nat, Tree${i}, List(Nat), Tree${i})
end
let build${i}(d: Nat, v: Nat) -> Tree${i} =>
    match d
    | 0 => Tree${i}/leaf(v, v)
    | e + 1 => Tree${i}/node(v, build${i}(e, v * 2), [v, v + 1], build${i}(e, v * 2 + 1))
    end;
let first${i}(xs: List(Nat)) -> Nat =>
    match 0 < List/length(xs) | true => List/get(xs, 0) | false => 0 end;
let raise${i}(xs: List(Nat)) -> List(Nat) =>
    match 0 < List/length(xs) | true => List/set(xs, 0, List/get(xs, 0) + 10) | false => xs end;
let sum${i}(t: Tree${i}) -> Nat =>
    match t | leaf(a, _) => a | node(a, l, xs, r) => a + sum${i}(l) + first${i}(xs) + sum${i}(r) end;
"#;

/// A write of the nodes and the lists down the left of a tree to a depth. It hands back what it does not reach, and so owns its tree whatever else is handed that tree: a writer that only took its tree apart would borrow one a search was handed first, and write nothing.
const DIG: &str = r#"
let dig${i}(d: Nat, t: Tree${i}) -> Tree${i} =>
    match d
    | 0 => t
    | e + 1 =>
        match t
        | leaf(a, b) => Tree${i}/leaf(a + 1, b)
        | node(a, l, xs, r) => Tree${i}/node(a + 1, dig${i}(e, l), raise${i}(xs), r)
        end
    end;
"#;

/// Two loops that hand back what they are handed, one of two things and one alone.
const PICK: &str = r#"
let pick${i}(@T: Type, n: Nat, a: T, b: T) -> T =>
    match n | 0 => a | m + 1 => pick${i}(m, b, a) end;
"#;
const HOLD: &str = r#"
let hold${i}(@T: Type, k: Nat, a: T) -> T => match k | 0 => a | m + 1 => hold${i}(m, a) end;
"#;

/// A search that stops on a tree, and one that stops on a list.
const SEARCHES: &str = r#"
let seek${i}(k: Nat, t: Tree${i}) -> Tree${i} =>
    match k
    | 0 => t
    | m + 1 => match t | leaf(_, _) => t | node(_, l, _, _) => seek${i}(m, l) end
    end;
let find${i}(k: Nat, t: Tree${i}) -> List(Nat) =>
    match t
    | leaf(a, _) => [a]
    | node(_, l, xs, _) => match k | 0 => xs | m + 1 => find${i}(m, l) end
    end;
"#;

/// What gives a part its second name, `Itself` giving none.
#[derive(Debug, Clone, Copy)]
enum Name {
    Itself,
    Picked,
    Joined,
    Answered,
    Found,
    Listed,
    Paired,
    Built,
    Captured,
    Appended,
    Sliced,
}

const NAMES: [Name; 11] = [
    Name::Itself,
    Name::Picked,
    Name::Joined,
    Name::Answered,
    Name::Found,
    Name::Listed,
    Name::Paired,
    Name::Built,
    Name::Captured,
    Name::Appended,
    Name::Sliced,
];

/// What is held of a tree: its left child, its list, or the tree itself.
#[derive(Debug, Clone, Copy)]
enum Part {
    Child,
    List,
    Whole,
}

/// Through which name the write goes: the whole tree's, or the part's, a tree held whole having its left child written.
#[derive(Debug, Clone, Copy)]
enum Write {
    Tree,
    Part,
}

/// Whose part is held, and what reads it after the write.
#[derive(Debug, Clone, Copy, PartialEq)]
enum Reader {
    /// The probe, a part of the tree it writes.
    Probe,
    /// The next round of a loop, which is handed the part.
    Round,
    /// The probe, a part of a tree `u` nothing writes.
    Apart,
}

/// The kinds of probe a program holds. A list written alone rebuilds no tree, so it stands in no probe of a part of another.
const PROBES: [(Part, Write, Reader); 17] = [
    (Part::Child, Write::Tree, Reader::Probe),
    (Part::Child, Write::Tree, Reader::Round),
    (Part::Child, Write::Tree, Reader::Apart),
    (Part::Child, Write::Part, Reader::Probe),
    (Part::Child, Write::Part, Reader::Round),
    (Part::Child, Write::Part, Reader::Apart),
    (Part::List, Write::Tree, Reader::Probe),
    (Part::List, Write::Tree, Reader::Round),
    (Part::List, Write::Tree, Reader::Apart),
    (Part::List, Write::Part, Reader::Probe),
    (Part::List, Write::Part, Reader::Round),
    (Part::Whole, Write::Tree, Reader::Probe),
    (Part::Whole, Write::Tree, Reader::Round),
    (Part::Whole, Write::Tree, Reader::Apart),
    (Part::Whole, Write::Part, Reader::Probe),
    (Part::Whole, Write::Part, Reader::Round),
    (Part::Whole, Write::Part, Reader::Apart),
];

/// How probe `i` gives `name` to `part` of the tree `tree`, `taken` in it, and how it has the part back from `held`; nothing where a part of its kind has no such name.
fn named(i: usize, name: Name, part: Part, tree: &str, taken: &str) -> Option<(String, String)> {
    let [other, missing] = match part {
        Part::List => ["[n, n]".into(), "[n, n]".into()],
        Part::Child | Part::Whole => [fill!("build${i}(n, 5)", i), fill!("build${i}(n, 6)", i)],
    };
    let element = |at: usize| {
        fill!(
            "(match List/try_get(held, ${at}) | some(z) => z | none() => ${missing} end)",
            at,
            missing
        )
    };

    let (given, back) = match (name, part) {
        (Name::Itself, _) => (taken.into(), "held".into()),
        (Name::Picked, _) => (
            fill!("pick${i}(n, ${taken}, ${other})", i, taken, other),
            "held".into(),
        ),
        (Name::Joined, _) => (
            fill!(
                "(match n % 2 | 0 => ${taken} | _ => ${other} end)",
                taken,
                other
            ),
            "held".into(),
        ),
        (Name::Answered, _) => (fill!("hold${i}(n, ${taken})", i, taken), "held".into()),
        (Name::Found, Part::Child) => (fill!("seek${i}(n - 1, ${tree})", i, tree), "held".into()),
        (Name::Found, Part::List) => (fill!("find${i}(n - 2, ${tree})", i, tree), "held".into()),
        (Name::Found, Part::Whole) => (fill!("seek${i}(n - 2, ${tree})", i, tree), "held".into()),
        (Name::Listed, _) => (
            fill!("pick${i}(n, [${taken}], [${other}])", i, taken, other),
            element(0),
        ),
        (Name::Paired, _) => (
            fill!("pick${i}(n, (${taken}, n), (${other}, n))", i, taken, other),
            "held.0".into(),
        ),
        (Name::Built, _) => (
            fill!(
                "pick${i}(n, Option/some(${taken}), Option/none())",
                i,
                taken
            ),
            fill!(
                "(match held | some(z) => z | none() => ${missing} end)",
                missing
            ),
        ),
        (Name::Captured, _) => (
            fill!(
                "pick${i}(n, () => ${taken}, () => ${other})",
                i,
                taken,
                other
            ),
            "held()".into(),
        ),
        (Name::Appended, Part::List) => (fill!("[..${taken}, n]", taken), "held".into()),
        (Name::Appended, Part::Child | Part::Whole) => (
            fill!("[..pick${i}(n, [${other}], []), ${taken}]", i, other, taken),
            element(1),
        ),
        (Name::Sliced, Part::List) => (
            fill!(
                "(match 0 < List/length(${taken}) | true => List/slice(${taken}, 0, 1) | false => ${taken} end)",
                taken
            ),
            "held".into(),
        ),
        (Name::Sliced, Part::Child | Part::Whole) => return None,
    };
    Some((given, back))
}

/// The definitions of probe `i`, and the call that enters it with a tree nothing else holds: it takes a part out of a tree, names it, writes, and has the part back, which it reads, or hands to its next round, that one's tree or, a list, beside a tree built new.
fn probe(
    i: usize,
    name: Name,
    part: Part,
    write: Write,
    reader: Reader,
) -> Option<(String, String)> {
    let [tree, child, list] = match reader {
        Reader::Probe | Reader::Round => ["t", "l", "xs"],
        Reader::Apart => ["u", "ul", "us"],
    };
    let taken = match part {
        Part::Child => child,
        Part::List => list,
        Part::Whole => tree,
    };
    let (given, back) = named(i, name, part, tree, taken)?;
    let (next, seen) = match (write, part) {
        (Write::Tree, _) => (fill!("dig${i}(n, t)", i), fill!("sum${i}(next)", i)),
        (Write::Part, Part::List) => (fill!("raise${i}(xs)", i), fill!("first${i}(next)", i)),
        (Write::Part, Part::Child | Part::Whole) => {
            (fill!("dig${i}(n, l)", i), fill!("sum${i}(next)", i))
        }
    };
    let naming = match name {
        Name::Itself | Name::Joined | Name::Sliced => "",
        Name::Answered => HOLD,
        Name::Found => SEARCHES,
        Name::Picked
        | Name::Listed
        | Name::Paired
        | Name::Built
        | Name::Captured
        | Name::Appended => PICK,
    };
    let mut definitions = fill!(&[TREE, DIG, naming].concat(), i);

    let read = match part {
        Part::Child | Part::Whole => fill!("sum${i}(back)", i),
        Part::List => fill!("first${i}(back)", i),
    };
    let (look, onward) = match part {
        Part::Child | Part::Whole => (fill!("sum${i}(t)", i), "back, h".into()),
        Part::List => (
            fill!("(sum${i}(t) + first${i}(h))", i),
            fill!("build${i}(n, k + 9), back", i),
        ),
    };
    let (stop, look, answer) = match reader {
        Reader::Probe | Reader::Apart => (
            "a".into(),
            String::new(),
            fill!("${read} * 1000 + ${seen}", read, seen),
        ),
        Reader::Round => (
            fill!("(acc * 5 + ${look}) % 1000003", look),
            fill!("let look = ${look};", look),
            fill!(
                "probe${i}(n, k, ${onward}, (acc * 5 + look + ${seen}) % 1000003)",
                i,
                onward,
                seen
            ),
        ),
    };
    let written = fill!(
        r#"${look}
            let held = ${given};
            let next = ${next};
            let back = ${back};
            ${answer}"#,
        look,
        given,
        next,
        back,
        answer
    );
    let written = match reader {
        Reader::Probe | Reader::Round => written,
        Reader::Apart => fill!(
            r#"let u = build${i}(n, 8);
            match u
            | leaf(a, _) => a
            | node(_, ul, us, _) =>
            ${written}
            end"#,
            i,
            written
        ),
    };
    let body = fill!(
        r#"match t
            | leaf(a, _) => ${stop}
            | node(_, l, xs, _) =>
            ${written}
            end"#,
        stop,
        written
    );
    let (definition, call) = match reader {
        Reader::Probe | Reader::Apart => (
            fill!(
                "let probe${i}(n: Nat, t: Tree${i}) -> Nat =>\n            ${body};\n",
                i,
                body
            ),
            fill!("probe${i}(n, build${i}(n, 1))", i),
        ),
        Reader::Round => (
            fill!(
                r#"let probe${i}(n: Nat, q: Nat, t: Tree${i}, h: List(Nat), acc: Nat) -> Nat =>
            match q
            | 0 => ${stop}
            | k + 1 =>
            ${body}
            end;
"#,
                i,
                stop,
                body
            ),
            fill!("probe${i}(n, n + 1, build${i}(n, 1), [n], 1)", i),
        ),
    };
    definitions.push_str(&definition);
    Some((definitions, call))
}

/// A write lands in a tree only where nothing else still reads what it writes, whatever name that goes by: each probe answers what it answers where nothing is rebuilt, and one holding a part of another tree rebuilds its own in place, so it is whose part is held that keeps a write out, and every name has programs a write is reached in.
#[test]
fn a_write_lands_only_where_no_name_of_what_it_writes_is_read_again() {
    let mut failures = Vec::new();
    for name in NAMES {
        let mut definitions = String::new();
        let mut calls = Vec::new();
        let mut kinds = Vec::new();
        for (i, (part, write, reader)) in PROBES.into_iter().enumerate() {
            if let Some((definition, call)) = probe(i, name, part, write, reader) {
                definitions.push_str(&definition);
                calls.push(fill!("Nat/to_str(${call})", call));
                kinds.push((i, (name, part, write, reader)));
            }
        }
        let calls = calls.join(", ");
        let source = program(&definitions, &fill!(r#"Str/join([${calls}], " ")"#, calls));

        let (lowered, rebuilt) = modules(&source);
        let mut kept = lowered;
        curios_cps::optimize(&mut kept);
        let [answers, expected] = [&rebuilt, &kept].map(|module| {
            let (status, output) = run(module, ARGUMENT);
            assert_eq!(status, 0, "{source}");
            let answers = String::from_utf8(output)
                .expect("numbers print as text")
                .split_whitespace()
                .map(String::from)
                .collect::<Vec<_>>();
            assert_eq!(answers.len(), kinds.len(), "{source}");
            answers
        });
        for ((&(i, kind), answer), expected) in kinds.iter().zip(answers).zip(expected) {
            if answer != expected {
                failures.push(format!("{kind:?} answers {answer} for {expected}"));
            }
            if kind.3 == Reader::Apart && rebuilds_of(&rebuilt, &fill!("/Tree${i}", i)) == 0 {
                failures.push(format!("{kind:?} rebuilds nothing"));
            }
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

/// A loop over a list of trees that keeps, by `kept`, what an earlier round read, updates the list on its last round and writes the tree the update left at another index; `carried` hands the list round as a parameter, and leaves it bound outside the loop otherwise. What is kept is a `type_`, read by `read`, `start` before the first round.
fn over_a_list(type_: &str, start: &str, kept: &str, read: &str, carried: bool) -> String {
    const LIST: &str = "[build(n, 1), build(n, 2), build(n, 3)]";
    let (bound, parameter, argument, first) = match carried {
        true => (
            String::new(),
            ", xs: List(Tree)",
            ", xs",
            format!(", {LIST}"),
        ),
        false => (format!("let xs = {LIST};"), "", "", String::new()),
    };

    program(
        &fill!(
            r#"
            ${PARTS}
            let probe(n: Nat) -> Nat =>
                ${bound}
                let go(k: Nat, i: Nat, p: ${type_}${parameter}) -> Nat =>
                    match i < List/length(xs)
                    | false => 0
                    | true =>
                        let e = List/get(xs, i);
                        match k
                        | 0 =>
                            let ys = List/set(xs, i, Tree/leaf(top(e), n));
                            let next = match 1 < List/length(ys)
                                | true => bump(List/get(ys, 1))
                                | false => Tree/leaf(n, n)
                                end;
                            ${read} * 1000 + sum(next)
                        | j + 1 => go(j, i + 1, ${kept}${argument})
                        end
                    end;
                go(n, 0, ${start}${first});
            "#,
            PARTS,
            bound,
            type_,
            parameter,
            read,
            kept,
            argument,
            start,
            first
        ),
        "probe(n)",
    )
}

/// An element a round of a loop read is kept past an update a later round makes, which replaces the element at its own index alone: kept by itself, in a list and in a closure, whether the list it was read out of is bound outside the loop or handed round it.
#[test]
fn an_element_an_earlier_round_read_is_as_it_was_after_an_update_at_a_later_index() {
    for carried in [false, true] {
        for (type_, start, kept, read, answer) in [
            ("Tree", "build(n, 9)", "e", "sum(p)", "49056"),
            (
                "List(Tree)",
                "[]",
                "[..p, e]",
                "List/fold(p, 0, (t, s) => s + sum(t))",
                "77056",
            ),
            ("() -> Nat", "() => 0", "() => sum(e)", "p()", "49056"),
        ] {
            let source = over_a_list(type_, start, kept, read, carried);
            let (_, module) = modules(&source);
            let (status, output) = run(&module, ARGUMENT);
            assert_eq!(status, 0, "{source}");
            assert_eq!(String::from_utf8_lossy(&output).trim(), answer, "{source}");
        }
    }
}

/// The same loop keeping no element, a tree of its own handed round instead, writes the updated list's tree in place: so it is the element kept that keeps the write of the test above out.
#[test]
fn an_update_in_a_loop_that_keeps_no_element_leaves_its_list_to_be_written() {
    for carried in [false, true] {
        let (_, module) = modules(&over_a_list("Tree", "build(n, 9)", "p", "sum(p)", carried));
        // One may be the leaf written over the element it replaces; the rest are `bump`'s.
        assert!(
            rebuilds_of(&module, "/Tree") > 1,
            "the list handed round the loop: {carried}"
        );
    }
}

/// A child of a loop's tree becomes the next round's while its own child is handed on beside it: what is held of the one that is written is as it was. Where the loop hands on what it was handed instead, the child is written in place.
#[test]
fn a_grandchild_handed_on_beside_the_child_is_as_it_was_after_the_child_is_written() {
    let source = |onward: &str| {
        program(
            &fill!(
                r#"
                ${PARTS}
                let go(k: Nat, t: Tree, g: Tree) -> Nat =>
                    match k
                    | 0 => let next = bump(t); sum(g) * 1000 + sum(next)
                    | j + 1 =>
                        match t
                        | leaf(a, _) => a
                        | node(_, l, _, r) => go(j, l, ${onward})
                        end
                    end;
                let probe(n: Nat) -> Nat => go(n - 1, build(n, 1), build(n, 9));
                "#,
                PARTS,
                onward
            ),
            "probe(n)",
        )
    };
    let handed = source("match l | leaf(_, _) => r | node(_, _, _, lr) => lr end");
    let (_, module) = modules(&handed);
    let (status, output) = run(&module, ARGUMENT);
    assert_eq!(status, 0, "{handed}");
    assert_eq!(String::from_utf8_lossy(&output).trim(), "5014", "{handed}");

    let (_, module) = modules(&source("g"));
    assert!(rebuilds_of(&module, "/Tree") > 0, "a tree of its own");
}

/// A part whose own name is dead is written into by no construction that something may still reach it past: `definitions` hold a `probe`, run at `n` and read as `result`. The module it ran is handed back.
fn assert_left_as_it_was(definitions: &str, result: &str, answer: &str) -> Module {
    let source = program(
        &fill!(
            r#"
            ${PARTS}
            let down(d: Nat, t: Tree) -> Nat =>
                match d
                | 0 => 0
                | e + 1 =>
                    match t
                    | leaf(a, _) => a
                    | node(a, l, _, r) => a + down(e, l) + down(e, r)
                    end
                end;
            ${definitions}
            "#,
            PARTS,
            definitions
        ),
        result,
    );
    let (_, module) = modules(&source);
    let (status, output) = run(&module, ARGUMENT);
    assert_eq!(status, 0, "{source}");
    assert_eq!(String::from_utf8_lossy(&output).trim(), answer, "{source}");

    module
}

/// A construction holding a tree is not built inside that tree's own child, which was looked into and is named no more; one holding another tree is.
///
/// The arm reads the child's list, which is what says the child is a row, and stores no field of the child, which would mark the tree shared.
#[test]
fn a_new_root_over_a_tree_is_not_built_in_the_trees_child() {
    let grow = |kept: &str| {
        fill!(
            r#"
            let grow(n: Nat, t: Tree, u: Tree, s: Tree) -> Tree =>
                match t
                | leaf(_, _) => t
                | node(_, l, _, _) =>
                    match l
                    | leaf(_, _) => t
                    | node(_, _, ys, _) => Tree/node(List/length(ys), ${kept}, [n], s)
                    end
                end;
            "#,
            kept
        )
    };
    let result = "down(n + 2, grow(n, build(n, 1), build(n, 3), build(n - 2, n)))";
    assert_left_as_it_was(&grow("t"), result, "32");
    let module = assert_left_as_it_was(&grow("u"), result, "74");
    assert!(
        rebuilds_of(&module, "/Tree") > 0,
        "a root over another tree"
    );
}

/// A tree read whole is as it was after a construction of its type between, its child looked into before that and named no more, whether the tree is only read afterwards or updated.
#[test]
fn a_tree_read_whole_is_as_it_was_after_a_value_is_built_past_its_child() {
    let probe = |read: &str| {
        fill!(
            r#"
            let probe(n: Nat, t: Tree) -> Nat =>
                match t
                | leaf(_, _) => 0
                | node(_, _, _, r) =>
                    match r
                    | leaf(_, _) => 0
                    | node(k, _, _, _) =>
                        let fresh = pick(n, Tree/leaf(n, k), Tree/leaf(k, n));
                        sum(${read}) * 1000 + sum(fresh)
                    end
                end;
            "#,
            read
        )
    };
    assert_left_as_it_was(&probe("t"), "probe(n, build(n + 1, 3))", "290002");
    assert_left_as_it_was(&probe("bump(t)"), "probe(n, build(n + 1, 3))", "305002");
}

/// A tree stored in a list is as it was after a construction past the store, its child looked into before it and named no more; one stored nowhere leaves its child to be written.
#[test]
fn a_child_named_no_more_is_not_written_once_its_tree_is_stored() {
    let probe = |stored: &str| {
        fill!(
            r#"
            let probe(n: Nat, t: Tree) -> Nat =>
                match t
                | leaf(a, _) => a
                | node(_, l, _, _) =>
                    match l
                    | leaf(a, _) => a
                    | node(_, _, ys, _) =>
                        let m = n + 2 * List/length(ys);
                        let held = pick(m, [${stored}], [build(n, 8)]);
                        let seen = sum(pick(n, Tree/leaf(n, n + 1), Tree/leaf(n + 1, n)));
                        let back = match List/try_get(held, 0)
                            | some(z) => z
                            | none() => build(n, 8)
                            end;
                        sum(back) * 1000 + seen
                    end
                end;
            "#,
            stored
        )
    };
    assert_left_as_it_was(&probe("t"), "probe(n, build(n, 1))", "28002");
    let module = assert_left_as_it_was(&probe("build(n, 3)"), "probe(n, build(n, 1))", "70002");
    assert!(rebuilds_of(&module, "/Tree") > 0, "a tree stored nowhere");
}

/// An element read at two indexes that are one at run time is not written under its first name once that name is dead, the second still reading it.
#[test]
fn an_element_named_no_more_is_not_written_while_another_index_names_it() {
    let probe = r#"
        let probe(n: Nat, i: Nat, j: Nat, ts: List(Tree)) -> Nat =>
            match i < List/length(ts)
            | false => 0
            | true =>
                match List/get(ts, i)
                | leaf(_, _) => 1
                | node(_, _, ys, _) =>
                    let m = j * List/length(ys);
                    match m < List/length(ts)
                    | false => 2
                    | true =>
                        let b = List/get(ts, m);
                        let seen = sum(pick(n, Tree/leaf(n, n + 1), Tree/leaf(n + 1, n)));
                        sum(b) * 1000 + seen
                    end
                end
            end;
    "#;
    assert_left_as_it_was(
        probe,
        "probe(n, n - 2, n % 2, pick(n, [build(n, 1)], [build(n, 8)]))",
        "28002",
    );
}
